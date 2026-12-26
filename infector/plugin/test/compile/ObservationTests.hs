{-# LANGUAGE OverloadedStrings #-}

{- | The observations of runs, the oracle that compares them, and the fixture that reports its values.
The oracle's cases build observations by hand, and the cases of the observer run @\/bin\/sh@ with a script.
-}
module ObservationTests (observationTests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (throwIO, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Char (isSpace)
import Data.Foldable (for_)
import Data.List (dropWhileEnd)
import Harness.Observation (
    Deadline (Deadline),
    Difference (DeadlinePassed, ErrorsDiffer, ExitCodesDiffer, OutputsDiffer),
    Observation (Finished, PassedDeadline),
    RunInPair (FirstRun, SecondRun),
    comparisonDeadline,
    firstDifference,
    observeRun,
    observeRuns,
 )
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (Workspace (workspaceUnitId), copyFixture, withWorkspace)
import Hedgehog (Gen, Property, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import SwitchBuilds (buildPlain, executableIn)
import SwitchPrograms (Program (Program, programBaseline, programDirectory, programModules), SweptProgram (sweptProgram), sweptPrograms)
import System.Directory (doesFileExist)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString)
import System.IO.Temp (withSystemTempDirectory)
import System.IO.Unsafe (unsafeInterleaveIO)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

observationTests :: Harness -> TestTree
observationTests harness = testGroup "observations" [oracleTests, runTests, reportingTests harness]

oracleTests :: TestTree
oracleTests =
    testGroup
        "oracle"
        [ testCase "names the first difference in the order of a passed deadline, the exit code, standard output, and standard error" $
            [ firstDifference (Finished ExitSuccess "a\n" "") (Finished ExitSuccess "a\n" "")
            , firstDifference (Finished ExitSuccess "a\n" "e") (Finished (ExitFailure 1) "b\n" "f")
            , firstDifference (Finished ExitSuccess "a\n" "e") (Finished ExitSuccess "b\n" "f")
            , firstDifference (Finished ExitSuccess "a\n" "e") (Finished ExitSuccess "a\n" "f")
            , firstDifference PassedDeadline (Finished (ExitFailure 1) "b\n" "f")
            , firstDifference (Finished ExitSuccess "" "") PassedDeadline
            ]
                @?= [ Nothing
                    , Just (ExitCodesDiffer ExitSuccess (ExitFailure 1))
                    , Just (OutputsDiffer "a\n" "b\n")
                    , Just (ErrorsDiffer "e" "f")
                    , Just (DeadlinePassed FirstRun)
                    , Just (DeadlinePassed SecondRun)
                    ]
        , testCase "never calls two runs that passed their deadlines equal" $
            (firstDifference PassedDeadline PassedDeadline, firstDifference (Finished ExitSuccess "" "") (Finished ExitSuccess "" ""))
                @?= (Just (DeadlinePassed FirstRun), Nothing)
        , testProperty "gives the one component in which two finished runs differ, with both values" oneComponentDiffers
        , testCase "compares both streams as bytes, so streams that differ in bytes that aren't UTF-8 alone differ" $
            [ firstDifference (Finished ExitSuccess "a\xFF" "") (Finished ExitSuccess "a\xFE" "")
            , firstDifference (Finished ExitSuccess "" "\x80") (Finished ExitSuccess "" "\xC3")
            ]
                @?= [Just (OutputsDiffer "a\xFF" "a\xFE"), Just (ErrorsDiffer "\x80" "\xC3")]
        ]

{- | Two finished runs that differ in one component give that component, with the first and the second value, as the difference.
Two equal finished runs give none.
-}
oneComponentDiffers :: Property
oneComponentDiffers = property $ do
    code <- forAll genExitCode
    output <- forAll genStream
    errors <- forAll genStream
    otherCode <- forAll (Gen.filter (/= code) genExitCode)
    otherOutput <- forAll (Gen.filter (/= output) genStream)
    otherErrors <- forAll (Gen.filter (/= errors) genStream)
    [ firstDifference (Finished code output errors) (Finished code output errors)
        , firstDifference (Finished code output errors) (Finished otherCode output errors)
        , firstDifference (Finished code output errors) (Finished code otherOutput errors)
        , firstDifference (Finished code output errors) (Finished code output otherErrors)
        ]
        === [Nothing, Just (ExitCodesDiffer code otherCode), Just (OutputsDiffer output otherOutput), Just (ErrorsDiffer errors otherErrors)]

genExitCode :: Gen ExitCode
genExitCode = Gen.element [ExitSuccess, ExitFailure 1, ExitFailure 2, ExitFailure 3]

-- | The bytes of a stream, any byte among them.
genStream :: Gen ByteString
genStream = Gen.bytes (Range.linear 0 12)

runTests :: TestTree
runTests =
    testGroup
        "runs"
        [ testCase "observes a finished run with its arguments, exactly its environment, its exit code, and both streams" finishedRun
        , testCase "observes the bytes that a run writes to each stream, with no decoding" rawBytes
        , testCase "gives the child a standard input at its end, so a child that reads it to the end finishes at once" inputAtEnd
        , testCase "reads both streams in full while the child writes more than a pipe holds to each in turn" largeOutput
        , testCase "observes a child that exits while a process it started holds the streams open as past its deadline" heldStreams
        , testCase "observes a run that outlives its deadline as past it within a bound, and the child's process is gone afterwards" endlessRun
        , testCase "observes a run under a deadline of zero as past it at once, and the child's process is gone afterwards" (nonPositiveDeadline 0)
        , testCase "observes a run under a negative deadline as past it at once, and the child's process is gone afterwards" (nonPositiveDeadline (-1))
        , testCase "observes runs at the same time, so runs that wait for each other all finish, and gives the observations in their order" simultaneousRuns
        , testCase "ends the child of a started run when an exception arrives before the start of the next run" exceptionBetweenStarts
        ]

{- | A list of runs that throws after its first run, and only once that run's child has written its process id.
The child loops for fifteen seconds, so it's gone within two seconds only when the observer ended it.
-}
exceptionBetweenStarts :: Assertion
exceptionBetweenStarts = withSystemTempDirectory "infector-observation" $ \directory -> do
    let processFile = directory </> "child.pid"
        childStarted = doesFileExist processFile >>= \started -> unless started (threadDelay 10000 *> childStarted)
    later <- unsafeInterleaveIO (childStarted *> throwIO (userError "no further run"))
    observed <- timeout bound (try (observeRuns comparisonDeadline (("/bin/sh", ["-c", script, "sh", processFile]) : later) searchPath))
    case observed of
        Just (Left failure) -> ioeGetErrorString failure @?= "no further run"
        Just (Right observations) -> assertFailure ("expected the exception of the list, got " <> show observations)
        Nothing -> assertFailure "the observer didn't return within the bound"
    processId <- dropWhileEnd isSpace <$> readFile processFile
    (status, _, _) <- readProcessWithExitCode "/bin/sh" ["-c", goneWithinTwoSeconds, "sh", processId] ""
    assertBool "the child's process outlived the exception" (status == ExitSuccess)
  where
    script :: String
    script = "echo $$ > \"$1.part\"; mv \"$1.part\" \"$1\"; i=0; while [ $i -lt 15 ]; do sleep 1; i=$((i + 1)); done"

    goneWithinTwoSeconds :: String
    goneWithinTwoSeconds = "i=0; while kill -0 \"$1\" 2>/dev/null; do [ $i -lt 20 ] || exit 1; sleep 0.1; i=$((i + 1)); done"

{- | Scripts that each create a file of its own name and then wait until the files of all three exist.
An observer that starts one run after the end of another waits for the first one until its deadline, which comes after the bound.
-}
simultaneousRuns :: Assertion
simultaneousRuns = withSystemTempDirectory "infector-observation" $ \directory -> do
    observed <- timeout bound (observeRuns comparisonDeadline [("/bin/sh", ["-c", script, "sh", directory, name]) | name <- names] searchPath)
    case observed of
        Just observations -> zipWith firstDifference observations [Finished ExitSuccess (Char8.pack name) "" | name <- names] @?= [Nothing, Nothing, Nothing]
        Nothing -> assertFailure "the observer didn't return within the bound, so it started one run after another"
  where
    names :: [String]
    names = ["first", "second", "third"]

    script :: String
    script = "cd \"$1\"; : > \"$2\"; until [ -e first ] && [ -e second ] && [ -e third ]; do sleep 0.1; done; printf '%s' \"$2\""

{- | A script that prints its argument, a variable of its environment, and the word @set@ when the environment holds the home directory.
It also writes to standard error and exits with status 3.
The script never prints the value of a variable that the suite's own environment holds.
-}
finishedRun :: Assertion
finishedRun = do
    observed <- timeout bound (observeRun comparisonDeadline "/bin/sh" ["-c", script, "sh", "an argument"] [("PROBE", "a value")])
    case observed of
        Just (Finished code output errors) -> (code, output, errors) @?= (ExitFailure 3, "an argument|a value|", "to standard error")
        Just PassedDeadline -> assertFailure "expected a finished run, got one past its deadline"
        Nothing -> assertFailure "the observer didn't return within the bound"
  where
    script :: String
    script = "printf '%s|%s|%s' \"$1\" \"$PROBE\" \"${HOME+set}\"; printf 'to standard error' >&2; exit 3"

{- | A script that writes bytes that aren't UTF-8 to standard output and to standard error.
An observer that decodes them, also with replacement characters, gives other bytes.
-}
rawBytes :: Assertion
rawBytes = do
    observed <- timeout bound (observeRun comparisonDeadline "/bin/sh" ["-c", "printf '\\377\\376a'; printf '\\200' >&2"] [])
    case observed of
        Just (Finished code output errors) -> (code, output, errors) @?= (ExitSuccess, "\xFF\xFE\&a", "\x80")
        Just PassedDeadline -> assertFailure "expected a finished run, got one past its deadline"
        Nothing -> assertFailure "the observer didn't return within the bound"

{- | A script that reads its standard input to the end and then writes a word.
An observer that leaves the input open makes the script wait until the deadline.
-}
inputAtEnd :: Assertion
inputAtEnd = do
    observed <- timeout bound (observeRun (Deadline 2000000) "/bin/sh" ["-c", "cat > /dev/null; printf read"] searchPath)
    case observed of
        Just (Finished code output errors) -> (code, output, errors) @?= (ExitSuccess, "read", "")
        Just PassedDeadline -> assertFailure "expected a finished run, got one past its deadline, so the input stayed open"
        Nothing -> assertFailure "the observer didn't return within the bound"

{- | A script that writes 200000 zero bytes to standard error and then as many to standard output, far more than a pipe holds.
An observer that reads one stream only after the other ended, or after the run ended, leaves the script blocked on a full pipe until the deadline.
The run needs a fraction of a second, so the observer must return within half of its deadline.
-}
largeOutput :: Assertion
largeOutput = do
    observed <- timeout 2500000 (observeRun (Deadline 5000000) "/bin/sh" ["-c", "head -c 200000 /dev/zero >&2; head -c 200000 /dev/zero"] searchPath)
    case observed of
        Just (Finished code output errors) -> (code, output == zeros, errors == zeros) @?= (ExitSuccess, True, True)
        Just PassedDeadline -> assertFailure "expected a finished run, got one past its deadline, so a full pipe blocked the child"
        Nothing -> assertFailure "the observer didn't return within half of its deadline, so a full pipe blocked the child"
  where
    zeros :: ByteString
    zeros = ByteString.replicate 200000 0

{- | A script that starts a process in the background, which holds both streams open for three seconds, and then exits at once.
The deadline covers the reading of the streams, so the observer must give a run past its deadline before the background process ends.
An observer that applies the deadline to the child's exit alone waits for the streams' end and gives a finished run.
-}
heldStreams :: Assertion
heldStreams = do
    observed <- timeout 2000000 (observeRun (Deadline 500000) "/bin/sh" ["-c", "sleep 3 & printf started"] searchPath)
    case observed of
        Just PassedDeadline -> pure ()
        Just finished -> assertFailure ("expected a run past its deadline, got " <> show finished)
        Nothing -> assertFailure "the observer didn't return before the background process ended"

-- | An environment with the search path of the system's commands alone.
searchPath :: [(String, String)]
searchPath = [("PATH", "/usr/bin:/bin")]

{- | A deadline of this many microseconds, zero or less, has passed when the run starts.
The script writes its process id to a file and loops for fifteen seconds, so the observer must end it.
The observer must give a run past its deadline within the bound, and no child that wrote its process id may exist afterward.
The observation runs in a thread of its own, so an observer that waits without end fails the case at the bound and can't hang the suite.
-}
nonPositiveDeadline :: Int -> Assertion
nonPositiveDeadline limit = withSystemTempDirectory "infector-observation" $ \directory -> do
    let processFile = directory </> "child.pid"
    result <- newEmptyMVar
    _ <- forkIO (observeRun (Deadline limit) "/bin/sh" ["-c", script, "sh", processFile] searchPath >>= putMVar result)
    observed <- timeout bound (takeMVar result)
    case observed of
        Just PassedDeadline -> pure ()
        Just finished -> assertFailure ("expected a run past its deadline, got " <> show finished)
        Nothing -> assertFailure "the observer didn't return within the bound, so it waited for a deadline that had passed"
    started <- doesFileExist processFile
    when started $ do
        processId <- dropWhileEnd isSpace <$> readFile processFile
        (status, _, _) <- readProcessWithExitCode "/bin/sh" ["-c", "kill -0 \"$1\" 2>/dev/null", "sh", processId] ""
        assertBool "the child's process still exists after the observer returned" (status /= ExitSuccess)
  where
    script :: String
    script = "echo $$ > \"$1\"; i=0; while [ $i -lt 15 ]; do sleep 1; i=$((i + 1)); done"

{- | A script that writes its process id to a file and loops, and that takes a second more to exit after the termination signal.
An observer that sends the signal and returns without waiting thus returns while the child still exists.
The file shows that the child started, and the null signal shows whether its process still exists.
-}
endlessRun :: Assertion
endlessRun = withSystemTempDirectory "infector-observation" $ \directory -> do
    let processFile = directory </> "child.pid"
    observed <- timeout bound (observeRun (Deadline 500000) "/bin/sh" ["-c", script, "sh", processFile] [("PATH", "/usr/bin:/bin")])
    case observed of
        Just PassedDeadline -> pure ()
        Just finished -> assertFailure ("expected a run past its deadline, got " <> show finished)
        Nothing -> assertFailure "the observer didn't return within the bound, so it waited past the deadline"
    started <- doesFileExist processFile
    assertBool "the child never wrote its process id, so the observer started no child" started
    processId <- dropWhileEnd isSpace <$> readFile processFile
    (status, _, _) <- readProcessWithExitCode "/bin/sh" ["-c", "kill -0 \"$1\" 2>/dev/null", "sh", processId] ""
    assertBool "the child's process still exists after the observer returned" (status /= ExitSuccess)
  where
    script :: String
    script = "echo $$ > \"$1\"; trap 'sleep 1; exit 0' TERM; while :; do sleep 1; done"

{- | The fixture that reports its values, built without the plugin in two workspaces with other unit ids and other source paths, at each level.
Both runs must print the expected lines, so a report that prints nothing fails, and the oracle must find no difference between them.
-}
reportingTests :: Harness -> TestTree
reportingTests harness =
    testGroup
        "reporting fixture"
        ( [ testCase ("reports values and exceptions alike in two workspaces with other unit ids and source paths, at " <> show optimisation) $
                reportedAlike harness optimisation
          | optimisation <- [minBound .. maxBound]
          ]
            <> [testCase "keeps the copy of the report module in each switch program that uses it the same as the reporting fixture's" sameReportCopies]
        )

{- | A copy of the program's directory takes no other directory along, so each switch program that reports its values holds its own copy of @Report.hs@.
Each copy must hold the bytes of the reporting fixture's module, whose cases in this group pin the report's behaviour.
-}
sameReportCopies :: Assertion
sameReportCopies = do
    let reporting = [program | swept <- sweptPrograms, let program = sweptProgram swept, "Report.hs" `elem` programModules program]
    assertBool "no switch program reports its values" (not (null reporting))
    original <- ByteString.readFile ("fixtures/switch/reported" </> "Report.hs")
    for_ reporting $ \program -> do
        copy <- ByteString.readFile (programDirectory program </> "Report.hs")
        assertBool ("the copy of the report module in " <> programDirectory program <> " differs from the reporting fixture's") (copy == original)

reportedAlike :: Harness -> Optimisation -> Assertion
reportedAlike harness optimisation = withWorkspace $ \first -> withWorkspace $ \second -> do
    assertBool "the two workspaces share a unit id" (workspaceUnitId first /= workspaceUnitId second)
    one <- buildAndObserve first
    other <- buildAndObserve second
    case one of
        Finished code output errors -> (code, output, errors) @?= (ExitSuccess, Char8.pack (unlines reportedLines), "")
        PassedDeadline -> assertFailure "expected a finished run of the fixture, got one past its deadline"
    firstDifference one other @?= Nothing
  where
    buildAndObserve :: Workspace -> IO Observation
    buildAndObserve workspace = do
        directory <- copyFixture workspace "fixtures/switch/reported"
        buildPlain harness workspace optimisation Program{programDirectory = directory, programModules = ["Main.hs", "Report.hs"], programBaseline = reportedLines}
        observeRun comparisonDeadline (executableIn workspace) [] []

{- | The lines that the fixture prints in every build: a value, an exception's type, and the message of an error call alone.
An error call whose message throws while the report forces it gives its type alone, and the reports after it still run.
A rendered text whose spine holds while one character throws gives that character's exception, so the report forces every character.
-}
reportedLines :: [String]
reportedLines =
    [ "sum: 6"
    , "quotient: threw ArithException"
    , "failure: threw ErrorCall: no value"
    , "nested: threw ErrorCall"
    , "glyph: threw ErrorCall: glyph"
    , "first: threw PatternMatchFail"
    , "pairs: threw ErrorCall: late element"
    ]

-- | The bound within which every observation of these cases must return, in microseconds: ten seconds.
bound :: Int
bound = 10000000
