{-# LANGUAGE OverloadedStrings #-}

{- | The contract of the campaign interpreter's suite runs, with real processes in a real temporary tree.
A suite stand-in is a shell script that the test writes into its tree, and a run of it gets a synthetic environment.
A stand-in only checks: it takes its expectations from its arguments or from a file of synthetic values beside it, and its exit status is its verdict.
It never writes or prints its environment, and no assertion shows an environment that a stand-in got.
Each run has a deadline, so a stand-in that never ends fails its test.
-}
module InterpreterRunContract (interpreterRunTests) where

import Control.Concurrent (ThreadId, forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, SomeException, bracket, try)
import Control.Monad (mfilter, unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.List (intercalate, sort)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Text.Read (decimal)
import Data.Typeable (Typeable, typeOf)
import Infector.Adapter.CampaignInterpreter (perform, performWithin)
import Infector.Adapter.Supervisor (newSupervisorWithGrace)
import Infector.Core.CampaignProgram (ScheduledRun (ScheduledRun), Step (AwaitRun, RunSuite, RunWithDeadline), SuiteOutputPaths (SuiteOutputPaths, suiteStandardError, suiteStandardOutput))
import Infector.Core.Duration (Microseconds (Microseconds))
import Infector.Core.Interruption (Waited (Answered))
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy))
import Infector.Core.Result (RunEnding (ExceededOutputLimit, Passed, TimedOut))
import Infector.Core.SuiteRun (DeadlineRunEnding (RunEndedAs), SuiteRun (SuiteRun))
import InterpreterTree (answer, answered, expectedBytes, namesIn, newCaseClock, readCaseClock, readFiveTimesMore, setCaseClock, superuser, withBase)
import ProcessLock (exclusively)
import StandInPipes (blockingLines, endedWithin, patience, startChildren, startedWithin, withStandInPipes, within)
import System.Directory (createDirectory, doesFileExist, doesPathExist, getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.Posix.Files (fileSize, getFileStatus, setFileMode)
import System.Posix.IO (FdOption (CloseOnExec), closeFd, createPipe, dup, dupTo, fdToHandle, setFdOption, stdInput)
import System.Posix.Signals (nullSignal, sigKILL, signalProcess)
import System.Posix.Types (ProcessID)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

interpreterRunTests :: TestTree
interpreterRunTests =
    testGroup
        "suite runs"
        [ testCase "runs with exactly the run's arguments, working directory, and environment" exactRun
        , testCase "gives the suite a standard input at its end from the start" standardInputAtEnd
        , testCase "truncates both output files and keeps a mebibyte of each stream whole" completeOutputs
        , testCase "takes the output files of a suite run as one value, and its deadline in microseconds" $
            [fieldsOf (RunSuite @()), fieldsOf (RunWithDeadline @()), fieldsOf (ScheduledRun @())]
                @?= ["SuiteRun -> SuiteOutputPaths", "Microseconds -> SuiteRun -> SuiteOutputPaths", "Microseconds -> SuiteRun -> SuiteOutputPaths"]
        , testCase "gives each output stream of a suite with a deadline and of a concurrent suite the file of its name" namedOutputs
        , testCase "answers the status of a suite that exited with 0 and with 3, and the signal of a suite that killed itself" endings
        , testCase "answers that a suite didn't start for each failure before the process exists, and no process ran" notStarted
        , testCase "ends the suite's process when an exception interrupts the wait, and passes the exception on" interruptedWait
        , testCase "ends a suite and its children once the supervisor's clock reaches the run's deadline and not a nanosecond sooner" deadlineEndsChild
        , testCase "ends a suite and its children once its two output files together pass the output cap, before its deadline" outputCapEndsGroup
        , testCase "ends a suite of a concurrent request and its children at the output cap too, before its deadline" scheduledOutputCap
        , testCase "counts an output file that the suite removed by its path as its first action, and ends the suite and its children at the output cap" removedOutputCap
        , testCase "answers that a suite didn't start for an output file that the user can write and can't read, and no process ran" unreadableOutput
        , testCase "gives the suite its three standard streams and no other descriptor of the test" noOtherDescriptor
        ]

-- | The arguments of the exact run, with a space, an empty argument, and a non-ASCII argument.
exactArguments :: [String]
exactArguments = ["--hide-successes", "--pattern=/layout/", "with space", "", "\201lan"]

-- | The synthetic environment of the exact run, with an empty value, a value with an equals sign, and a non-ASCII value.
exactEnvironment :: FilePath -> Map String String
exactEnvironment trace =
    Map.fromList
        [ ("INFECTOR_TRACE", trace)
        , ("INFECTOR_ACTIVE", "0123456789abcdef")
        , ("LAYOUT_TITLE", "\201lan \12487\12540\12479")
        , ("EMPTY", "")
        , ("SETTING", "a=b")
        , ("PATH", "/work/bin")
        ]

-- | A shell word that holds this text as it stands.
quoted :: String -> String
quoted text = "'" <> concatMap (\character -> if character == '\'' then "'\\''" else [character]) text <> "'"

-- | The bytes of a stand-in with these lines after its first.
script :: [String] -> ByteString
script body = encodeUtf8 (Text.pack (unlines ("#!/bin/sh" : body)))

-- | Writes an executable stand-in at this path with these lines after its first.
standIn :: FilePath -> [String] -> IO ()
standIn path body = do
    ByteString.writeFile path (script body)
    permissions <- getPermissions path
    setPermissions path (setOwnerExecutable True permissions)

-- | What the test process's own standard input is during a run.
type ParentInput :: Type
data ParentInput
    = -- | The standard input that the test process has.
      SharedInput
    | -- | A pipe whose writing end stays open, so a suite that inherits it never reaches its end.
      OpenPipe

{- | The ending of a run of a suite, which must end within its deadline.
The run holds the process-wide lock, and it swaps the test's own standard input for an open pipe only while it holds the lock.
-}
runWithin :: ParentInput -> SuiteRun -> FilePath -> FilePath -> IO (Maybe ProcessEnding)
runWithin input run standardOutput standardError =
    exclusively . parent $
        timeout (20 * 1000000) (answer (RunSuite run SuiteOutputPaths{suiteStandardOutput = standardOutput, suiteStandardError = standardError} id))
            >>= maybe (assertFailure "the run passed its deadline of 20 seconds") answered
  where
    parent :: IO a -> IO a
    parent = case input of
        SharedInput -> id
        OpenPipe -> withOpenStandardInput

{- | Runs the action in a thread of its own.
It gives the thread and the wait for the action's result, which holds an exception as its text, or nothing once the bound of 'within' passed.
-}
inOwnThread :: IO a -> IO (ThreadId, IO (Maybe (Either String a)))
inOwnThread action = do
    result <- newEmptyMVar
    thread <- forkIO (try @SomeException action >>= putMVar result . either (Left . show) Right)
    pure (thread, within (takeMVar result))

{- | A suite that blocks with two children, under a deadline of two seconds on a clock that the case sets.
The first readings include the run's start, which can follow the suite's start line.
The supervisor goes on reading its clock while the clock stands a nanosecond before the deadline, and it reads the clock no more once it ended the run.
-}
deadlineEndsChild :: Assertion
deadlineEndsChild = withBase $ \base -> withStandInPipes base "timed" $ \pipes -> exclusively $ do
    let suite = base </> "timed-suite"
    standIn suite (blockingLines "timed" pipes)
    clock <- newCaseClock
    supervisor <- newSupervisorWithGrace (readCaseClock clock)
    (_, result) <- inOwnThread (performWithin supervisor (RunWithDeadline 2000000 (plainRun base suite []) (outputsIn base) id))
    startedWithin pipes >>= (@?= Just "timed")
    readFiveTimesMore clock >>= assertEqual "five more readings of the clock from the run's start" True
    setCaseClock clock 1999999999
    readFiveTimesMore clock >>= assertEqual "five more readings of the clock a nanosecond before the deadline" True
    setCaseClock clock 2000000000
    result >>= (@?= Just (Right (Right (Answered (Just (RunEndedAs TimedOut))))))
    endedWithin pipes >>= assertBool "expected the suite's children to end with the suite"

{- | The cap in bytes on the two output files of one run together, as its decision record states it.
The case restates the value, so a change of the cap fails here until this line follows it.
-}
outputCap :: Int
outputCap = 67108864

{- | The stand-in starts two children that hold its liveness pipe, and it waits for them after its writes.
It writes half of the cap to its standard output and one byte more than the other half to its standard error.
Neither file alone passes the cap, and the deadline is an hour, so the cap on both files together ends the run.
A run that the cap leaves alone gives no answer before the wait's bound, and the case then compares nothing with the expected ending.
The stand-in writes a bounded amount, since an endless write would fill the disk of a host whose interpreter has no cap.
-}
outputCapEndsGroup :: Assertion
outputCapEndsGroup = floodedBy (const []) (\run outputs -> RunWithDeadline unreachedDeadline run outputs id)

{- | The same stand-in as the one run of a concurrent request, which the campaign sends for its check of interference.
The worker that waits for the run ends its group at the cap and answers as the single request does.
-}
scheduledOutputCap :: Assertion
scheduledOutputCap = floodedBy (const []) (\run outputs -> AwaitRun (ScheduledRun unreachedDeadline run outputs (\_ _ reply -> reply) :| []))

{- | The stand-in removes its standard output file by its path as its first action, before it starts its children.
It then floods both streams, and its standard output goes through the descriptor that it got at its start.
The removed file keeps growing, so the cap ends the run as it ends any other.
The interpreter opened both files for reading before the process existed, so the verdict depends on no order of the two processes.
An interpreter that reads the sizes by the two paths fails the request at its first poll after the removal.
-}
removedOutputCap :: Assertion
removedOutputCap = floodedBy removingOutput (\run outputs -> RunWithDeadline unreachedDeadline run outputs id)

{- | An output file that the interpreter can write and can't read, first as the standard output and then as the standard error.
Each request answers that the suite didn't start, since the interpreter opens both files for reading before the process exists.
The stand-in makes a sentinel file as its first action, and no sentinel may exist after the requests.
A process that the interpreter ends before that action leaves no sentinel either, so each unreadable file must keep its seven bytes too.
The interpreter truncates an output file on its way to the process's start, after both opens for reading.
The superuser reads any file, so for that user both requests run the stand-in, and each file ends empty.
-}
unreadableOutput :: Assertion
unreadableOutput = withBase $ \base -> do
    let suite = base </> "sentinel-suite"
        sentinel = base </> "sentinel"
        unreadable = [base </> "stdout-1", base </> "stderr-2"]
        request (output, errors) = RunWithDeadline (Microseconds patience) (plainRun base suite []) SuiteOutputPaths{suiteStandardOutput = output, suiteStandardError = errors} id
    standIn suite [": > " <> quoted sentinel, "exit 0"]
    traverse_ (\path -> ByteString.writeFile path "earlier" >> setFileMode path 0o200) unreadable
    results <- traverse (exclusively . perform . request) [(base </> "stdout-1", base </> "stderr-1"), (base </> "stdout-2", base </> "stderr-2")]
    ran <- doesPathExist sentinel
    sizes <- traverse (fmap fileSize . getFileStatus) unreadable
    root <- superuser
    (results, ran, sizes) @?= if root then (replicate 2 (Right (Answered (Just (RunEndedAs Passed)))), True, [0, 0]) else (replicate 2 (Right (Answered Nothing)), False, [7, 7])

-- | The writes of a stand-in that floods both streams: half of the cap to its standard output, and one byte more than the other half to its standard error.
bothStreams :: [String]
bothStreams = [flood "standard-output-line" (outputCap `div` 2), flood "standard-error-line" (outputCap - outputCap `div` 2 + 1) <> " 1>&2"]

-- | The first line of a stand-in that removes the file at this path, its standard output, before any other action.
removingOutput :: FilePath -> [String]
removingOutput standardOutput = ["/bin/rm " <> quoted standardOutput]

-- | A command that writes this many bytes of this line, repeated, to its standard output.
flood :: String -> Int -> String
flood line count = "/usr/bin/yes " <> line <> " | /usr/bin/head -c " <> show count

{- | The flooding stand-in under the request that this function gives for its run and its two output files.
The stand-in begins with the first lines for its standard output's path, and then it starts its children and floods both streams.
-}
floodedBy :: (FilePath -> [String]) -> (SuiteRun -> SuiteOutputPaths -> Step (Waited (Maybe DeadlineRunEnding))) -> Assertion
floodedBy first requested = withBase $ \base -> withStandInPipes base "flood" $ \pipes -> exclusively $ do
    let suite = base </> "flooding-suite"
        run = requested (plainRun base suite []) (outputsIn base)
    standIn suite (first (suiteStandardOutput (outputsIn base)) <> startChildren "flood" pipes <> bothStreams <> ["wait \"$!\""])
    ending <- within (perform run)
    started <- startedWithin pipes
    ended <- endedWithin pipes
    (ending, started, ended) @?= (Just (Right (Answered (Just (RunEndedAs ExceededOutputLimit)))), Just "flood", True)

-- | A minimal run of this stand-in with these arguments in the base directory.
plainRun :: FilePath -> FilePath -> [String] -> SuiteRun
plainRun base suite arguments = SuiteRun suite arguments base (Map.fromList [("INFECTOR_TRACE", base </> "trace")]) (base </> "trace")

-- | The output files @stdout@ and @stderr@ of a run in this directory.
outputsIn :: FilePath -> SuiteOutputPaths
outputsIn directory = SuiteOutputPaths{suiteStandardOutput = directory </> "stdout", suiteStandardError = directory </> "stderr"}

-- | An hour, which no wait of the suite reaches, since each ends after 'patience'.
unreachedDeadline :: Microseconds
unreachedDeadline = Microseconds (30 * patience)

-- | The types of a request's fields before its continuation.
fieldsOf :: (Typeable request) => request -> Text
fieldsOf = fst . Text.breakOn " -> (" . Text.pack . show . typeOf

-- | A suite with a deadline and the one run of a concurrent request, each with output files in a directory of its own.
namedOutputs :: Assertion
namedOutputs = withBase $ \base -> do
    let suite = base </> "naming-suite"
        run = plainRun base suite []
        single outputs = RunWithDeadline unreachedDeadline run outputs id
        concurrent outputs = AwaitRun (ScheduledRun unreachedDeadline run outputs (\_ _ reply -> reply) :| [])
    standIn suite ["echo output", "echo error 1>&2"]
    observed <- traverse (observe base) [("single", single), ("concurrent", concurrent)]
    observed @?= replicate 2 (Just (Right (Answered (Just (RunEndedAs Passed)))), "output\n", "error\n")
  where
    observe :: FilePath -> (FilePath, SuiteOutputPaths -> Step (Waited (Maybe DeadlineRunEnding))) -> IO (Maybe (Either Text (Waited (Maybe DeadlineRunEnding))), ByteString, ByteString)
    observe base (name, requested) = do
        let outputs = outputsIn (base </> name)
        createDirectory (base </> name)
        ending <- exclusively (within (perform (requested outputs)))
        (ending,,) <$> expectedBytes (suiteStandardOutput outputs) <*> expectedBytes (suiteStandardError outputs)

{- | A stand-in that compares its arguments, its working directory, and its environment with expectations, and exits with 0 when all match.
Its status names the first check that failed: 101 the count of the arguments, 102 an argument, 103 the working directory, and 104 the environment.
The check of the environment leaves out the three names that the shell adds on its own.
They hold the present working directory, the shell level, and the last command.
The expected environment sits in a file of synthetic values beside the stand-in, and the stand-in compares without showing either side.
-}
exactRun :: Assertion
exactRun = withBase $ \base -> do
    let suite = base </> "exact-suite"
        expected = base </> "expected-environment"
        directory = base </> "package"
        trace = base </> "trace"
        environment = exactEnvironment trace
    createDirectory directory
    createDirectory trace
    ByteString.writeFile expected (encodeUtf8 (Text.pack (intercalate "\n" (sort [name <> "=" <> value | (name, value) <- Map.toList environment]))))
    standIn suite $
        ["[ \"$#\" -eq " <> show (length exactArguments) <> " ] || exit 101"]
            <> ["[ \"$" <> show index <> "\" = " <> quoted argument <> " ] || exit 102" | (index, argument) <- zip [1 :: Int ..] exactArguments]
            <> [ "[ \"$(pwd -P)\" = " <> quoted directory <> " ] || exit 103"
               , "actual=$(/usr/bin/env | /usr/bin/grep -v -e '^PWD=' -e '^SHLVL=' -e '^_=' | /usr/bin/sort)"
               , "expected=$(/bin/cat " <> quoted expected <> ")"
               , "[ \"$actual\" = \"$expected\" ] || exit 104"
               , "exit 0"
               ]
    ending <- runWithin SharedInput (SuiteRun suite exactArguments directory environment trace) (base </> "stdout") (base </> "stderr")
    ending @?= Just (ExitedWith 0)

{- | The stand-in replaces itself with @cat@, which copies its standard input to its standard output.
The end of the input must come at once and without an error.
A closed standard input fails the read with a status other than 0, and a byte on it reaches the output file.
During the run, the test's own standard input is a pipe that stays open, so a suite that inherits it never reaches its end.
Such an input makes the run pass its deadline.
Both of the pipe's own descriptors close on exec, so no child holds the writing end.
Once the test closes that end, a @cat@ that inherited the reading end reaches its end and exits, even when the interpreter left it running.
-}
standardInputAtEnd :: Assertion
standardInputAtEnd = withBase $ \base -> do
    let suite = base </> "stdin-suite"
    standIn suite ["exec /bin/cat"]
    ending <- runWithin OpenPipe (plainRun base suite []) (base </> "stdout") (base </> "stderr")
    output <- expectedBytes (base </> "stdout")
    (ending, output) @?= (Just (ExitedWith 0), "")

{- | Runs an action while the test's own standard input is a pipe whose writing end stays open, and restores the standard input afterward.
The pipe's own two descriptors close on exec, so a child inherits only descriptor 0, the copy of the reading end.
Only 'runWithin' calls it, inside the process-wide lock, so no other test's child can inherit the pipe.
-}
withOpenStandardInput :: IO a -> IO a
withOpenStandardInput action =
    bracket (dup stdInput) (\saved -> dupTo saved stdInput >> closeFd saved) $ \_ ->
        bracket createPipe (\(readEnd, writeEnd) -> closeFd readEnd >> closeFd writeEnd) $ \(readEnd, writeEnd) -> do
            traverse_ (\descriptor -> setFdOption descriptor CloseOnExec True) [readEnd, writeEnd]
            _ <- dupTo readEnd stdInput
            action

-- | The bytes of a mebibyte of this line, repeated.
mebibyteOf :: ByteString -> ByteString
mebibyteOf line = ByteString.take mebibyte (ByteString.concat (replicate (mebibyte `div` ByteString.length line + 1) line))

mebibyte :: Int
mebibyte = 1048576

{- | The stand-in writes a mebibyte to each stream.
Both files held two mebibytes of other bytes before, so a write that appends instead of truncating fails.
-}
completeOutputs :: Assertion
completeOutputs = withBase $ \base -> do
    let suite = base </> "output-suite"
        standardOutput = base </> "stdout"
        standardError = base </> "stderr"
    ByteString.writeFile standardOutput (ByteString.replicate (2 * mebibyte) 120)
    ByteString.writeFile standardError (ByteString.replicate (2 * mebibyte) 121)
    standIn
        suite
        [ "/usr/bin/yes standard-output-line | /usr/bin/head -c " <> show mebibyte
        , "/usr/bin/yes standard-error-line | /usr/bin/head -c " <> show mebibyte <> " 1>&2"
        , "exit 0"
        ]
    ending <- runWithin SharedInput (plainRun base suite []) standardOutput standardError
    ending @?= Just (ExitedWith 0)
    outputs <- traverse expectedBytes [standardOutput, standardError]
    assertBool
        ("expected a mebibyte of each line in each file, but got " <> show (map ByteString.length outputs) <> " bytes")
        (outputs == [mebibyteOf "standard-output-line\n", mebibyteOf "standard-error-line\n"])

endings :: Assertion
endings = withBase $ \base -> do
    let exiting = base </> "exiting-suite"
        killing = base </> "killing-suite"
    standIn exiting ["exit \"$1\""]
    standIn killing ["kill -KILL $$", "exit 0"]
    results <- traverse (\(suite, arguments) -> runWithin SharedInput (plainRun base suite arguments) (base </> "stdout") (base </> "stderr")) [(exiting, ["0"]), (exiting, ["3"]), (killing, [])]
    results @?= [Just (ExitedWith 0), Just (ExitedWith 3), Just (KilledBy 9)]

{- | A missing executable, an executable without its executable bit, a missing working directory, an output file below a missing directory, and an output path that names a directory.
Each answers that the suite didn't start.
The stand-in makes a sentinel file when it runs, so a missing sentinel shows that no process ran.
After each case, each output file is absent or empty.
-}
notStarted :: Assertion
notStarted = withBase $ \base -> do
    let suite = base </> "sentinel-suite"
        plain = base </> "plain-suite"
        sentinel = base </> "sentinel"
        outputDirectory = base </> "output-directory"
        standardError = base </> "stderr"
        body = [": > " <> quoted sentinel, "exit 0"]
    standIn suite body
    ByteString.writeFile plain (script body)
    createDirectory outputDirectory
    let cases =
            [ (plainRun base (base </> "missing-suite") [], base </> "stdout-1")
            , (plainRun base plain [], base </> "stdout-2")
            , (SuiteRun suite [] (base </> "missing-directory") (Map.fromList [("INFECTOR_TRACE", base </> "trace")]) (base </> "trace"), base </> "stdout-3")
            , (plainRun base suite [], base </> "missing-directory" </> "stdout")
            , (plainRun base suite [], outputDirectory)
            ]
    results <- traverse (\(run, standardOutput) -> runWithin SharedInput run standardOutput standardError) cases
    ran <- doesPathExist sentinel
    outputs <- traverse absentOrEmpty ([standardOutput | (_, standardOutput) <- take 4 cases] <> [standardError])
    directory <- namesIn outputDirectory
    (results, ran, outputs, directory) @?= (replicate 5 Nothing, False, replicate 5 True, [])
  where
    absentOrEmpty :: FilePath -> IO Bool
    absentOrEmpty path = do
        exists <- doesFileExist path
        if exists then ByteString.null <$> ByteString.readFile path else pure True

{- | A stand-in writes its own process id into the per-test tree and then replaces itself with a sleep of ten minutes.
A deadline of two seconds around the request interrupts the interpreter's wait.
The deadline's exception must come through, so the result is the timeout and never a fixed line.
The interpreter must end the process on the way, so the process vanishes within five seconds.
The process counts as vanished when a signal of number 0 can't reach it, which also means that the interpreter reaped it.
The case ends a process that the interpreter left behind, so no sleep outlives the case.
It signals the process only while the process is still there, and never a process id of 1 or below, so a reused id stays safe.
-}
interruptedWait :: Assertion
interruptedWait = withBase $ \base -> do
    let suite = base </> "sleeping-suite"
        processFile = base </> "suite-process"
    standIn suite ["echo $$ > " <> quoted processFile, "exec /bin/sleep 600"]
    result <- exclusively (timeout (2 * 1000000) (perform (RunSuite (plainRun base suite []) (outputsIn base) id)))
    written <- expectedBytes processFile
    process <- maybe (assertFailure "expected the stand-in's process id above 1") (pure . fromIntegral) (mfilter (> 1) (processId (decodeUtf8Lenient written)))
    gone <- goneWithin process (50 :: Int)
    unless gone (endProcess process)
    (either (const "a fixed line") (const "an answer") <$> result, gone) @?= (Nothing :: Maybe String, True)
  where
    -- The decimal number on the first line that the stand-in wrote, or nothing when that line holds anything else.
    processId :: Text -> Maybe Int
    processId text = case decimal (Text.takeWhile (/= '\n') text) of
        Right (number, "") -> Just number
        _ -> Nothing

    -- Whether the process has vanished, asked every tenth of a second for this many tries.
    goneWithin :: ProcessID -> Int -> IO Bool
    goneWithin process tries = do
        reached <- either (\(_ :: IOException) -> False) (const True) <$> try (signalProcess nullSignal process)
        if not reached then pure True else if tries <= 0 then pure False else threadDelay 100000 >> goneWithin process (tries - 1)

    -- Ends a process whose id exceeds 1 and that a signal of number 0 still reaches, and nothing else.
    endProcess :: ProcessID -> IO ()
    endProcess process = do
        stillThere <- not <$> goneWithin process 0
        when (process > 1 && stillThere) (either (\(_ :: IOException) -> ()) id <$> try (signalProcess sigKILL process))

{- | The test holds a pipe whose writing end a child could inherit, and it starts a stand-in that marks its start and sleeps for three seconds.
While the stand-in still runs, the test closes its own writing end and reads the pipe.
The read reaches the end within one second only when no child holds a copy of the writing end.
The stand-in ends by itself, so an interpreter that passes the descriptor on leaves no process behind.
The whole case holds the process-wide lock, so no other test's child can inherit the pipe.
-}
noOtherDescriptor :: Assertion
noOtherDescriptor = withBase $ \base -> exclusively $ do
    let suite = base </> "holding-suite"
        started = base </> "started"
    standIn suite [": > " <> quoted started, "exec /bin/sleep 3"]
    (readEnd, writeEnd) <- createPipe
    reader <- fdToHandle readEnd
    finished <- newEmptyMVar
    _ <- forkIO (try (perform (RunSuite (plainRun base suite []) (outputsIn base) id)) >>= putMVar finished)
    running <- waitFor started (30 :: Int)
    closeFd writeEnd
    ended <- timeout 1000000 (ByteString.hGetContents reader)
    result <- timeout (20 * 1000000) (takeMVar finished)
    (running, ended, fmap (either (\(failure :: IOException) -> Left (show failure)) (either (Left . show) Right)) result)
        @?= (True, Just "", Just (Right (Answered (Just (ExitedWith 0)))))
  where
    -- Whether the file appears, asked every tenth of a second for this many tries.
    waitFor :: FilePath -> Int -> IO Bool
    waitFor path tries = do
        exists <- doesFileExist path
        if exists then pure True else if tries <= 0 then pure False else threadDelay 100000 >> waitFor path (tries - 1)
