{-# LANGUAGE OverloadedStrings #-}

{- | The contract of the interpreter's waits under a supervisor whose record the test sets, with real processes in a real temporary tree.
Each stand-in is a shell script that the test writes into its tree, and the interpreter starts it as a suite, a compiler, or a package tool.
A stand-in that blocks never ends by itself, and its pipes tell the test when it started and when its group ended, as "StandInPipes" says.
The test sets the supervisor's record and never signals a process itself.
Every case that starts a process holds the process-wide lock, so no other test's child inherits the test's pipes.
-}
module InterpreterInterruptionContract (interpreterInterruptionTests) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (SomeException, try)
import Control.Monad (void)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import GHC.Clock (getMonotonicTime)
import Infector.Adapter.CampaignInterpreter (interpretProjectWithin, performWithin)
import Infector.Adapter.Supervisor (Ending (TerminatedFirst), Interruption (Interruption), Supervisor, awaitChild, endChildren, newSupervisor, newSupervisorWithGrace, platformSignal, recordSignal, startChild)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignProgram (Step (InterfaceUsesManifest, MakeDirectories, ReadInterfaceEvidence, RegisteredPluginLibrary, RunSuite, RunWithDeadline), request)
import Infector.Core.CommandLine (PluginLocation (PluginLocation))
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Terminate), Waited, signalNumber, waited)
import Infector.Core.SuiteRun (SuiteRun (SuiteRun))
import InterpreterTree (withBase)
import ProcessLock (exclusively)
import StandInPipes (StandInPipes, blockingLines, endedWithin, notedWithin, outlivingLines, startedWithin, withStandInPipes, within)
import System.Directory (createDirectory, doesPathExist, getPermissions, setOwnerExecutable, setPermissions)
import System.FilePath ((</>))
import System.Process (proc)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

interpreterInterruptionTests :: TestTree
interpreterInterruptionTests =
    testGroup
        "interrupted waits"
        [ testCase "answers each wait with the recorded signal before it starts a process, and starts none" beforeStart
        , testCase "answers the project's lock with the recorded signal before it takes the lock, and performs no request" lockBeforeStart
        , testCase "ends the group of a suite, a suite with a deadline, two compilers, and a package tool once the record is set during the wait, and answers with the signal" duringWait
        , testCase "starts no package tool after the record ended the compiler's wait" noLaterChild
        , testCase "ends the group of a running child for a second signal" secondSignal
        , testCase "ends a suite whose group ignores SIGTERM at once, whatever the grace of a building child" suiteAtOnce
        , testCase "gives a building child's group SIGTERM first, which ends a child that handles it" buildingTerminated
        , testCase "ends a building child's group that outlives SIGTERM with SIGKILL once the grace passed" buildingAfterGrace
        , testCase "ends a building child's group that outlives SIGTERM at once for a second signal" buildingSecondSignal
        , testCase "gives each interrupting signal the platform's number that the core reports" signalNumbers
        ]

-- | A waiting request, whose answer the cases inspect only for its signal.
type AnyStep :: Type
data AnyStep = forall a. AnyStep (Step (Waited a))

-- | The five waiting requests that a case can perform without the search path, each of which starts the stand-in at this path in this directory.
waitingSteps :: FilePath -> FilePath -> [AnyStep]
waitingSteps directory executable =
    [ suiteStep directory executable
    , AnyStep (RunWithDeadline 20000000 (suiteRun directory executable) (directory </> "stdout") (directory </> "stderr") id)
    , AnyStep (InterfaceUsesManifest executable (directory </> "Module.hi.infector.json") "edits" id)
    , AnyStep (ReadInterfaceEvidence executable (directory </> "Module.hi") Nothing id)
    , AnyStep (RegisteredPluginLibrary directory executable (PluginLocation (directory </> "db") (UnitId "infector-plugin-0-inplace")) id)
    ]

-- | The run of the suite at this path in this directory, as 'RunSuite' starts it.
suiteStep :: FilePath -> FilePath -> AnyStep
suiteStep directory executable = AnyStep (RunSuite (suiteRun directory executable) (directory </> "stdout") (directory </> "stderr") id)

-- | A run of the stand-in at this path in this directory, with a trace directory beside it.
suiteRun :: FilePath -> FilePath -> SuiteRun
suiteRun directory executable = SuiteRun executable [] directory (Map.fromList [("INFECTOR_TRACE", directory </> "trace")]) (directory </> "trace")

-- | The signal of each case by its position, so the cases cover all three.
signalFor :: Int -> InterruptingSignal
signalFor index = case index `mod` 3 of
    0 -> Hangup
    1 -> Interrupt
    _ -> Terminate

-- | The signal of a request's answer under the supervisor, nothing for an answer of its own, or the fixed line.
interruptionOf :: Supervisor -> AnyStep -> IO (Either String (Maybe InterruptingSignal))
interruptionOf supervisor (AnyStep step) = either (Left . show) (Right . waited Just (const Nothing)) <$> performWithin supervisor step

-- | Writes an executable stand-in at this path with these lines after its first.
standIn :: FilePath -> [String] -> IO ()
standIn path body = do
    ByteString.writeFile path (encodeUtf8 (Text.pack (unlines ("#!/bin/sh" : body))))
    permissions <- getPermissions path
    setPermissions path (setOwnerExecutable True permissions)

-- | A shell word that holds this text as it stands.
quoted :: String -> String
quoted text = "'" <> concatMap (\character -> if character == '\'' then "'\\''" else [character]) text <> "'"

-- | The output of a compiler's @--info@ whose library directory sits in this directory, so the package tool beside the compiler is the one found.
infoOutput :: FilePath -> String
infoOutput directory = "printf '%s\\n' " <> quoted (show [("LibDir" :: String, directory </> "lib"), ("Project version", "9.14.2")])

{- | Each request with the record set before it starts: the answer is the signal, and no stand-in started.
The stand-in leaves a sentinel when it runs, so a missing sentinel shows that nothing started.
-}
beforeStart :: Assertion
beforeStart = withBase $ \base -> exclusively $ do
    let executable = base </> "sentinel-stand-in"
        sentinel = base </> "started"
        cases :: [(Int, AnyStep)]
        cases = zip [0 ..] (waitingSteps base executable)
    standIn executable [": > " <> quoted sentinel, infoOutput base]
    answers <- traverse (\(index, step) -> newSupervisor >>= \supervisor -> recordSignal supervisor (signalFor index) >> within (interruptionOf supervisor step)) cases
    ran <- doesPathExist sentinel
    (answers, ran) @?= ([Just (Right (Just (signalFor index))) | (index, _) <- cases], False)

-- | The project's lock with the record set: the answer is the signal, and the program's first request, which makes a directory, never runs.
lockBeforeStart :: Assertion
lockBeforeStart = withBase $ \base -> do
    supervisor <- newSupervisor
    _ <- recordSignal supervisor Terminate
    answer <- within (interpretProjectWithin supervisor (request (MakeDirectories [base </> "made"] ())))
    made <- doesPathExist (base </> "made")
    (fmap (fmap (waited Just (const Nothing))) answer, made) @?= (Just (Right (Just Terminate)), False)

{- | Starts the request in a thread of its own, waits for the stand-in's start line, and applies the action to the supervisor.
It gives the start line, the request's answer, and whether the liveness pipe ended.
A request that gives no answer within ten seconds, or that fails with an exception, gives its failure as text.
-}
blockedRequest :: Supervisor -> AnyStep -> StandInPipes -> IO () -> IO (Maybe String, Either String (Maybe InterruptingSignal), Bool)
blockedRequest supervisor step pipes act = (\(line, answer, ended, _) -> (line, answer, ended)) <$> blockedWait (interruptionOf supervisor step) pipes act

-- | Runs the wait as 'blockedRequest' runs a request, and also gives the seconds from the action's start to the wait's answer.
blockedWait :: IO (Either String (Maybe InterruptingSignal)) -> StandInPipes -> IO () -> IO (Maybe String, Either String (Maybe InterruptingSignal), Bool, Double)
blockedWait wait pipes act = do
    answer <- newEmptyMVar
    _ <- forkIO (try @SomeException wait >>= putMVar answer)
    line <- startedWithin pipes
    acted <- getMonotonicTime
    act
    result <- within (takeMVar answer)
    answered <- getMonotonicTime
    ended <- endedWithin pipes
    pure (line, maybe (Left "no answer within ten seconds") (either (Left . show) id) result, ended, answered - acted)

-- | The wait for a building child that the stand-in at this path starts, with the signal of an interruption, or nothing when the child ended.
buildingWait :: Supervisor -> FilePath -> IO (Either String (Maybe InterruptingSignal))
buildingWait supervisor executable =
    Right . either (\(Interruption signal) -> Just signal) (const Nothing)
        <$> try @Interruption (startChild supervisor TerminatedFirst (proc executable []) >>= awaitChild supervisor . snd)

{- | A suite stand-in that ignores @SIGTERM@ under a grace of a minute for a building child.
The record ends its group at once, so the answer arrives within ten seconds.
-}
suiteAtOnce :: Assertion
suiteAtOnce = withBase $ \base -> withStandInPipes base "suite" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
    standIn executable ("trap '' TERM" : blockingLines "suite" pipes)
    supervisor <- newSupervisorWithGrace 60000000
    result <- blockedRequest supervisor (suiteStep base executable) pipes (void (recordSignal supervisor Terminate))
    result @?= (Just "suite", Right (Just Terminate), True)

{- | A building stand-in that ends by @SIGTERM@ and leaves a marker in its handler, under a grace of a minute.
The answer within ten seconds and the marker show that @SIGTERM@ came first and ended the group.
-}
buildingTerminated :: Assertion
buildingTerminated = withBase $ \base -> withStandInPipes base "builder" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
        marker = base </> "terminated"
        handler = "trap " <> quoted ("printf '%s\\n' terminated > " <> quoted marker <> "; exit 143") <> " TERM"
        (opening, waiting) = splitAt 2 (blockingLines "builder" pipes)
    standIn executable (opening <> [handler] <> waiting)
    supervisor <- newSupervisorWithGrace 60000000
    (line, answer, ended, _) <- blockedWait (buildingWait supervisor executable) pipes (void (recordSignal supervisor Interrupt))
    noted <- notedWithin marker
    (line, answer, ended, noted) @?= (Just "builder", Right (Just Interrupt), True, Just ["terminated"])

{- | A building stand-in whose group outlives @SIGTERM@, under a grace of three tenths of a second.
The marker shows that @SIGTERM@ came first, and the group still ends, no sooner than the grace after the record.
-}
buildingAfterGrace :: Assertion
buildingAfterGrace = withBase $ \base -> withStandInPipes base "builder" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
        marker = base </> "terminated"
    standIn executable (outlivingLines marker "builder" pipes)
    supervisor <- newSupervisorWithGrace 300000
    (line, answer, ended, seconds) <- blockedWait (buildingWait supervisor executable) pipes (void (recordSignal supervisor Hangup))
    noted <- notedWithin marker
    (line, answer, ended, noted) @?= (Just "builder", Right (Just Hangup), True, Just ["term"])
    assertBool ("expected the group to end no sooner than the grace, but it ended after " <> show seconds <> " s") (seconds >= 0.3)

{- | A building stand-in whose group outlives @SIGTERM@, under a grace of a minute.
Once the marker shows the first signal's @SIGTERM@, ending every child's group as a second signal does ends the group within ten seconds.
-}
buildingSecondSignal :: Assertion
buildingSecondSignal = withBase $ \base -> withStandInPipes base "builder" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
        marker = base </> "terminated"
    standIn executable (outlivingLines marker "builder" pipes)
    supervisor <- newSupervisorWithGrace 60000000
    (line, answer, ended, _) <-
        blockedWait (buildingWait supervisor executable) pipes $ do
            _ <- recordSignal supervisor Terminate
            notedWithin marker >>= (@?= Just ["term"])
            endChildren supervisor
    (line, answer, ended) @?= (Just "builder", Right (Just Terminate), True)

{- | Each blocking request: the test waits for the stand-in's line, sets the record, and expects the signal as the answer and the end of the liveness pipe.
The compiler of the last request answers @--info@, so the stand-in that blocks there is the package tool beside it.
-}
duringWait :: Assertion
duringWait = withBase $ \base -> do
    let names :: [String]
        names = ["suite", "deadline-suite", "manifest-compiler", "evidence-compiler", "package-tool"]
    results <- traverse (blockedCase base) (zip [0 ..] names)
    results @?= [(Just name, Right (Just (signalFor index)), True) | (index, name) <- zip [0 ..] names]

-- | One case of 'duringWait' in a directory of its own below the base.
blockedCase :: FilePath -> (Int, String) -> IO (Maybe String, Either String (Maybe InterruptingSignal), Bool)
blockedCase base (index, name) = do
    let directory = base </> name
        executable = directory </> "stand-in"
    createDirectory directory
    withStandInPipes directory name $ \pipes -> exclusively $ do
        if name == "package-tool"
            then standIn executable [infoOutput directory] >> standIn (directory </> "ghc-pkg") (blockingLines name pipes)
            else standIn executable (blockingLines name pipes)
        supervisor <- newSupervisor
        blockedRequest supervisor (waitingSteps directory executable !! index) pipes (void (recordSignal supervisor (signalFor index)))

-- | The compiler blocks on @--info@ and the record ends it, so the package tool beside it, which would leave a sentinel, never starts.
noLaterChild :: Assertion
noLaterChild = withBase $ \base -> withStandInPipes base "compiler" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
        sentinel = base </> "package-tool-started"
    standIn executable (blockingLines "compiler" pipes)
    standIn (base </> "ghc-pkg") [": > " <> quoted sentinel]
    supervisor <- newSupervisor
    result <- blockedRequest supervisor (waitingSteps base executable !! 4) pipes (void (recordSignal supervisor Interrupt))
    toolStarted <- doesPathExist sentinel
    (result, toolStarted) @?= ((Just "compiler", Right (Just Interrupt), True), False)

{- | A suite blocks with an empty record.
Ending every running child's group as a second signal does then ends the suite and its child.
-}
secondSignal :: Assertion
secondSignal = withBase $ \base -> withStandInPipes base "suite" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
    standIn executable (blockingLines "suite" pipes)
    supervisor <- newSupervisor
    (line, _, ended) <- blockedRequest supervisor (suiteStep base executable) pipes (endChildren supervisor)
    (line, ended) @?= (Just "suite", True)

-- | The platform's numbers of the three signals equal the numbers that the core reports in an exit status.
signalNumbers :: Assertion
signalNumbers = map (fromIntegral . platformSignal) [minBound .. maxBound] @?= map signalNumber [minBound .. maxBound :: InterruptingSignal]
