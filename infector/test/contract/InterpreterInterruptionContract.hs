{-# LANGUAGE OverloadedStrings #-}

{- | The contract of the interpreter's waits under a supervisor whose record the test sets, with real processes in a real temporary tree.
Each stand-in is a shell script that the test writes into its tree, and the interpreter starts it as a suite, a compiler, or a package tool.
A stand-in that blocks never ends by itself, and its pipes tell the test when it started and when its group ended, as "StandInPipes" says.
The test sets the supervisor's record and never signals a process itself.
Every case that starts a process holds the process-wide lock, so no other test's child inherits the test's pipes.
-}
module InterpreterInterruptionContract (interpreterInterruptionTests) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Exception (AsyncException (ThreadKilled), SomeException, bracket, try)
import Control.Monad (unless, void)
import Data.ByteString qualified as ByteString
import Data.IORef (atomicModifyIORef', newIORef, readIORef, writeIORef)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import Infector.Adapter.CampaignInterpreter (interpret, interpretProjectWithin, performWithin)
import Infector.Adapter.Supervisor (Ending (KilledAtOnce, TerminatedFirst), GuardFailure (GuardFailure), Interruption (Interruption), Supervisor, awaitChild, diagnosedText, endChild, endChildren, interruptIfRecorded, newGuardedSupervisor, newSupervisor, newSupervisorWith, platformSignal, recordSignal, startChild)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignProgram (Program, ScheduledRun, Step (AwaitRun, InterfaceUsesManifest, MakeDirectories, ReadInterfaceEvidence, RegisteredPluginLibrary), SuiteOutputPaths (SuiteOutputPaths, suiteStandardError, suiteStandardOutput), deadlineRunStep, request, scheduledSuiteRun, suiteRunStep)
import Infector.Core.CommandLine (PluginLocation (PluginLocation))
import Infector.Core.Duration (Microseconds (Microseconds, microsecondsCount))
import Infector.Core.Interruption (Delivery (FirstSignal, SameInterruption, SecondSignal), InterruptingSignal (Hangup, Interrupt, Quit, Terminate), MonotonicTime (MonotonicTime), Waited (Answered), signalNumber, waited)
import Infector.Core.Result (RunEnding (Passed))
import Infector.Core.SuiteRun (DeadlineRunEnding (RunEndedAs), SuiteRun (SuiteRun))
import InterpreterTree (withBase)
import ProcessLock (exclusively)
import StandInPipes (StandInPipes (pipesAlive, pipesRelease, pipesReleased, pipesStart, pipesStartEnd), awaited, blockingLines, endedWithin, holdingLines, notedWithin, outlivingLines, patience, startedWithin, withStandInPipes, within)
import System.Directory (createDirectory, doesPathExist, getPermissions, removeDirectoryRecursive, setOwnerExecutable, setOwnerWritable, setPermissions)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (hClose, hFlush, hGetLine, hPutStrLn)
import System.Info (os)
import System.Posix.IO (FdOption (CloseOnExec), OpenFileFlags (cloexec, creat), OpenMode (WriteOnly), closeFd, defaultFileFlags, dup, dupTo, fdToHandle, openFd, setFdOption, stdError)
import System.Posix.Types (Fd)
import System.Process (proc)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

interpreterInterruptionTests :: TestTree
interpreterInterruptionTests =
    testGroup
        "interrupted waits"
        [ testCase "answers each wait with the recorded signal before it starts a process, and starts none" beforeStart
        , testCase "answers the project's lock with the recorded signal before it takes the lock, and performs no request" lockBeforeStart
        , testCase "ends the group of a suite, a suite with a deadline, two compilers, and a package tool once the record is set during the wait, and answers with the signal" duringWait
        , testCase "starts no package tool after the record ended the compiler's wait" noLaterChild
        , testCase "ends the wait for a compiler's output at the record while a process outside the compiler's group holds the output, and closes infector's end of it" heldOutput
        , testCase "ends the group of a running child for a second signal" secondSignal
        , testCase "stops outstanding workers before a single concurrent request returns" oneCompletion
        , testCase "stops both groups when the thread waiting for a concurrent run ends" cancelledWait
        , testCase "rejects a guard that ends without a start reply or an exit report" missingGuardReport
        , testCase "can end children while a guard has yet to acknowledge the start" guardStarting
        , testCase "ends a suite whose group ignores SIGTERM, though the clock of a building child's grace stands still" suiteAtOnce
        , testCase "gives a building child's group SIGTERM first, which ends a child that handles it" buildingTerminated
        , testCase "gives a building child's group that outlives SIGTERM one SIGTERM, and SIGKILL once its clock reaches the grace and not a nanosecond sooner" buildingAfterGrace
        , testCase "ends a building child's group that outlives SIGTERM for a second signal, though the clock of its grace stands still" buildingSecondSignal
        , testCase "ends the reads of a failed command's standard error a second on its clock after their start, while a process outside the command's group keeps the pipe filled, and relays what they took" filledError
        , testCase "gives each interrupting signal the platform's number that the core reports" signalNumbers
        , testCase "takes a signal less than a second after the first or before its reading as the same interruption, and one a second after it as the second signal" deliveryWindow
        , testCase "answers a child that SIGTERM ended with the signal that the record gets within a twentieth of a second, and a child that SIGKILL ended at once" lateRecord
        , testCase "keeps the signal of a program that ran below a linked plugin library when the link's temporary directory can't go" linkedLibrary
        ]

-- | A waiting request, whose answer the cases inspect only for its signal.
type AnyStep :: Type
data AnyStep = forall a. AnyStep (Step (Waited a))

-- | The waiting requests that can start a stand-in at the given path without searching the environment.
waitingSteps :: FilePath -> FilePath -> [AnyStep]
waitingSteps directory executable =
    [ suiteStep directory executable
    , AnyStep (deadlineRunStep unreachedDeadline (suiteRun directory executable) (outputsIn directory) id)
    , AnyStep (InterfaceUsesManifest executable (directory </> "Module.hi.infector.json") "edits" id)
    , AnyStep (ReadInterfaceEvidence executable (directory </> "Module.hi") Nothing id)
    , AnyStep (RegisteredPluginLibrary directory executable (PluginLocation (directory </> "db") (UnitId "infector-plugin-0-inplace")) id)
    , AnyStep (AwaitRun (scheduledSuiteRun unreachedDeadline (suiteRun directory executable) (outputsIn directory) (\_ _ -> id) :| []))
    ]

{- | A deadline that no wait of the suite reaches: an hour, where each wait ends after 'patience'.
A run that a defect leaves alone thus gives no answer, and its case fails at the wait.
-}
unreachedDeadline :: Microseconds
unreachedDeadline = Microseconds (30 * patience)

{- | A supervisor whose clock stands still, so the grace of a building child never passes.
The grace is an hour, so it passes on no other clock either before a wait of the suite ends.
-}
newSupervisorOnStillClock :: IO Supervisor
newSupervisorOnStillClock = newSupervisorWith (microsecondsCount unreachedDeadline) (pure (MonotonicTime 0))

-- | The run of the suite at this path in this directory, as 'RunSuite' starts it.
suiteStep :: FilePath -> FilePath -> AnyStep
suiteStep directory executable = AnyStep (suiteRunStep (suiteRun directory executable) (outputsIn directory) id)

-- | The output files @stdout@ and @stderr@ of a run in this directory.
outputsIn :: FilePath -> SuiteOutputPaths
outputsIn directory = SuiteOutputPaths{suiteStandardOutput = directory </> "stdout", suiteStandardError = directory </> "stderr"}

-- | The output files of the concurrent run with this name in this directory.
outputsOf :: FilePath -> FilePath -> SuiteOutputPaths
outputsOf directory name = SuiteOutputPaths{suiteStandardOutput = directory </> name <.> "out", suiteStandardError = directory </> name <.> "err"}

-- | A run of the stand-in at this path in this directory, with a trace directory beside it.
suiteRun :: FilePath -> FilePath -> SuiteRun
suiteRun directory executable = SuiteRun executable [] directory (Map.fromList [("INFECTOR_TRACE", directory </> "trace")]) (directory </> "trace")

-- | The signal of each case by its position, so five or more cases cover every signal.
signalFor :: Int -> InterruptingSignal
signalFor index = cycle [minBound .. maxBound] !! index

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
A request that gives no answer before the bound of 'within' passes, or that fails with an exception, gives its failure as text.
-}
blockedRequest :: Supervisor -> AnyStep -> StandInPipes -> IO () -> IO (Maybe String, Either String (Maybe InterruptingSignal), Bool)
blockedRequest supervisor step = blockedWait (interruptionOf supervisor step)

-- | Runs the wait as 'blockedRequest' runs a request.
blockedWait :: IO (Either String (Maybe InterruptingSignal)) -> StandInPipes -> IO () -> IO (Maybe String, Either String (Maybe InterruptingSignal), Bool)
blockedWait wait pipes act = do
    answer <- newEmptyMVar
    _ <- forkIO (try @SomeException wait >>= putMVar answer)
    line <- startedWithin pipes
    act
    result <- within (takeMVar answer)
    ended <- endedWithin pipes
    pure (line, maybe (Left "no answer before the wait's bound") (either (Left . show) id) result, ended)

-- | The wait for a building child that the stand-in at this path starts, with the signal of an interruption, or nothing when the child ended.
buildingWait :: Supervisor -> FilePath -> IO (Either String (Maybe InterruptingSignal))
buildingWait supervisor executable =
    Right . either (\(Interruption signal) -> Just signal) (const Nothing)
        <$> try @Interruption (startChild supervisor TerminatedFirst (proc executable []) >>= awaitChild supervisor . snd)

{- | A suite stand-in that ignores @SIGTERM@, under a supervisor whose clock stands still.
The record ends its group at once, so the wait answers, where a wait for a building child's grace would give no answer.
-}
suiteAtOnce :: Assertion
suiteAtOnce = withBase $ \base -> withStandInPipes base "suite" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
    standIn executable ("trap '' TERM" : blockingLines "suite" pipes)
    supervisor <- newSupervisorOnStillClock
    result <- blockedRequest supervisor (suiteStep base executable) pipes (void (recordSignal supervisor Terminate))
    result @?= (Just "suite", Right (Just Terminate), True)

{- | A building stand-in that ends by @SIGTERM@ and leaves a marker in its handler, under a supervisor whose clock stands still.
The answer and the marker show that @SIGTERM@ came first and ended the group, since no grace passes on that clock.
-}
buildingTerminated :: Assertion
buildingTerminated = withBase $ \base -> withStandInPipes base "builder" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
        marker = base </> "terminated"
        handler = "trap " <> quoted ("printf '%s\\n' terminated > " <> quoted marker <> "; exit 143") <> " TERM"
        (opening, waiting) = splitAt 2 (blockingLines "builder" pipes)
    standIn executable (opening <> [handler] <> waiting)
    supervisor <- newSupervisorOnStillClock
    (line, answer, ended) <- blockedWait (buildingWait supervisor executable) pipes (void (recordSignal supervisor Interrupt))
    noted <- notedWithin marker
    (line, answer, ended, noted) @?= (Just "builder", Right (Just Interrupt), True, Just ["terminated"])

{- | A building stand-in whose group outlives @SIGTERM@, under a grace of three tenths of a second on a clock that the case sets.
The marker shows that @SIGTERM@ came first, and its one line after the group's end shows that the grace sent no further @SIGTERM@.
The supervisor goes on reading its clock while the clock stands a nanosecond before the grace, and the wait answers once the clock reaches the grace.
A supervisor that ends the group reads its clock at most four more times: once for the start of the grace, once as its wait ends, and twice as the wait's exception ends the child again.
A supervisor that ended the group sooner would thus never give a fifth reading, and the case would fail at the wait for those readings.
-}
buildingAfterGrace :: Assertion
buildingAfterGrace = withBase $ \base -> withStandInPipes base "builder" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
        marker = base </> "terminated"
    standIn executable (outlivingLines marker "builder" pipes)
    clock <- newIORef (0, 0 :: Int)
    supervisor <- newSupervisorWith 300000 (atomicModifyIORef' clock (\(reading, readings) -> ((reading, readings + 1), MonotonicTime reading)))
    let readFiveTimesMore :: IO ()
        readFiveTimesMore = do
            (_, before) <- readIORef clock
            let poll :: IO ()
                poll = readIORef clock >>= \(_, readings) -> unless (readings >= before + 5) (threadDelay 1000 >> poll)
            awaited "five more readings of the supervisor's clock" poll
        standAt :: Word64 -> IO ()
        standAt reading = atomicModifyIORef' clock (\(_, readings) -> ((reading, readings), ()))
    result <- blockedWait (buildingWait supervisor executable) pipes $ do
        _ <- recordSignal supervisor Hangup
        notedWithin marker >>= (@?= Just ["term"])
        readFiveTimesMore
        standAt 299999999
        readFiveTimesMore
        standAt 300000000
    noted <- notedWithin marker
    (result, noted) @?= ((Just "builder", Right (Just Hangup), True), Just ["term"])

{- | A building stand-in whose group outlives @SIGTERM@, under a supervisor whose clock stands still.
Once the marker shows the first signal's @SIGTERM@, ending every child's group as a second signal does ends the group, since no grace passes on that clock.
-}
buildingSecondSignal :: Assertion
buildingSecondSignal = withBase $ \base -> withStandInPipes base "builder" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
        marker = base </> "terminated"
    standIn executable (outlivingLines marker "builder" pipes)
    supervisor <- newSupervisorOnStillClock
    result <-
        blockedWait (buildingWait supervisor executable) pipes $ do
            _ <- recordSignal supervisor Terminate
            notedWithin marker >>= (@?= Just ["term"])
            endChildren supervisor
    result @?= (Just "builder", Right (Just Terminate), True)

{- | Each blocking request: the test waits for the stand-in's line, sets the record, and expects the signal as the answer and the end of the liveness pipe.
The compiler of the package request answers @--info@, so the stand-in that blocks there is the package tool beside it.
-}
duringWait :: Assertion
duringWait = withBase $ \base -> do
    let names :: [String]
        names = ["suite", "deadline-suite", "manifest-compiler", "evidence-compiler", "package-tool", "scheduled-suite"]
    results <- traverse (blockedCase base) (zip [0 ..] names)
    results @?= [(Just name, Right (Just (signalFor index)), True) | (index, name) <- zip [0 ..] names]

{- | The second suite waits for the first to hold its liveness pipe.
Finishing the single step must release the first suite and its children before the test releases them.
-}
oneCompletion :: Assertion
oneCompletion = withBase $ \base -> withStandInPipes base "held" $ \pipes -> exclusively $ do
    let scheduled :: FilePath -> ScheduledRun (FilePath, Bool, Waited (Maybe DeadlineRunEnding))
        scheduled name =
            let suite = SuiteRun (base </> name) [] base Map.empty (base </> name <.> "trace")
             in scheduledSuiteRun unreachedDeadline suite (outputsOf base name) (\start end reply -> (name, start <= end, reply))
    standIn (base </> "held") (blockingLines "held" pipes)
    standIn (base </> "done") ["read -r key < " <> quoted (pipesStart pipes), "[ \"$key\" = held ]"]
    supervisor <- newSupervisor
    let held = scheduled "held"
        pair = AwaitRun (held :| [scheduled "done"])
        aborted :: Maybe (Either Text.Text (FilePath, Bool, Waited (Maybe DeadlineRunEnding)))
        aborted = Just (Left "infector: can't run suites concurrently")
    within (performWithin supervisor pair)
        >>= (@?= Just (Right ("done", True, Answered (Just (RunEndedAs Passed)))))
    endedWithin pipes >>= assertBool "the single request left a group running"
    within (performWithin supervisor (AwaitRun (held :| [held])))
        >>= (@?= aborted)
    let dropped = request pair >> request (AwaitRun (scheduled "done" :| []))
    within (interpret dropped) >>= (@?= aborted)
    endedWithin pipes >>= assertBool "dropping an outstanding run left its group alive"

-- | The interpreter can lose its own thread in the middle of a wait.
cancelledWait :: Assertion
cancelledWait = withBase $ \base -> withStandInPipes base "left" $ \left -> withStandInPipes base "right" $ \right -> exclusively $ do
    let scheduled name = scheduledSuiteRun unreachedDeadline (suiteRun (base </> name) (base </> name </> "suite")) (outputsOf base name) (\_ _ _ -> ())
        prepare name pipes = do
            createDirectory (base </> name)
            standIn (base </> name </> "suite") (blockingLines name pipes)
        pair = AwaitRun (scheduled "left" :| [scheduled "right"])
    prepare "left" left
    prepare "right" right
    done <- newEmptyMVar
    thread <- forkIO (try @AsyncException (interpret (request pair)) >>= putMVar done)
    starts <- traverse startedWithin [left, right]
    within (killThread thread) >>= (@?= Just ())
    within (takeMVar done) >>= (@?= Just (Left ThreadKilled))
    starts @?= [Just "left", Just "right"]
    traverse endedWithin [left, right] >>= (@?= [True, True])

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

{- | A process outside the compiler's group keeps its output open during the interface query or @--info@.
The compiler ends at once or waits for that process, and the test sets the record once the process started.
Each wait answers with the signal, and infector closes its end of the output, so the process's write after the test releases it fails.
-}
heldOutput :: Assertion
heldOutput = withBase $ \base -> do
    let cases :: [(Int, Bool)]
        cases = [(index, waits) | index <- [3, 4], waits <- [False, True]]
    results <- traverse (heldCase base) cases
    results @?= [(Just "holder", Right (Just (signalFor index)), Just ["refused"]) | (index, _) <- cases]

-- | One case of 'heldOutput' in a directory of its own below the base.
heldCase :: FilePath -> (Int, Bool) -> IO (Maybe String, Either String (Maybe InterruptingSignal), Maybe [String])
heldCase base (index, waits) = do
    let directory = base </> (show index <> if waits then "-waiting" else "-ended")
        executable = directory </> "stand-in"
        marker = directory </> "written"
    createDirectory directory
    withStandInPipes directory "holder" $ \pipes -> exclusively $ do
        standIn executable (holdingLines "holder" marker waits pipes)
        supervisor <- newSupervisor
        (line, answer, _) <- blockedRequest supervisor (waitingSteps directory executable !! index) pipes (void (recordSignal supervisor (signalFor index)))
        pipesReleased pipes
        (line,answer,) <$> notedWithin marker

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

{- | Signals recorded under a clock that the test sets.
The record takes the first one, and a later one less than a second after it or before its reading changes nothing.
One a second or more after the first one is the second signal.
The record keeps the first signal throughout.
-}
deliveryWindow :: Assertion
deliveryWindow = do
    now <- newIORef (MonotonicTime 5000000000)
    supervisor <- newSupervisorWith 0 (readIORef now)
    let deliveredAt :: Word64 -> InterruptingSignal -> IO Delivery
        deliveredAt reading signal = writeIORef now (MonotonicTime reading) >> recordSignal supervisor signal
    deliveries <-
        sequence
            [ deliveredAt 5000000000 Terminate
            , deliveredAt 5999999999 Interrupt
            , deliveredAt 4000000000 Hangup
            , deliveredAt 6000000000 Quit
            ]
    recorded <- try @Interruption (interruptIfRecorded supervisor)
    (deliveries, either (\(Interruption signal) -> Just signal) (const Nothing) recorded)
        @?= ([FirstSignal, SameInterruption, SameInterruption, SecondSignal], Just Terminate)

{- | Waits for a stand-in that ends itself by a signal while the record is empty, under a clock that the test sets.
A child that @SIGTERM@ ended gets a wait for a late record, and a record set during that wait makes the answer the signal.
Without one, the answer is the child's own ending once the clock passed a twentieth of a second.
A child that @SIGKILL@ ended gets no such wait, so its answer comes under a clock that never moves.
-}
lateRecord :: Assertion
lateRecord = withBase $ \base -> exclusively $ do
    let terminated = base </> "terminated"
        killed = base </> "killed"
    standIn terminated ["kill -TERM $$"]
    standIn killed ["kill -KILL $$"]
    recordedLate <- do
        (clock, read') <- frozenClock
        supervisor <- newSupervisorWith 0 clock
        answer <- newEmptyMVar
        _ <- forkIO (endingOf supervisor terminated >>= putMVar answer)
        _ <- within (takeMVar read')
        _ <- recordSignal supervisor Terminate
        within (takeMVar answer)
    unrecorded <- do
        readings <- newIORef 0
        supervisor <- newSupervisorWith 0 (atomicModifyIORef' readings (\reading -> (reading + 20000000, MonotonicTime reading)))
        within (endingOf supervisor terminated)
    killedAtOnce <- do
        (clock, read') <- frozenClock
        supervisor <- newSupervisorWith 0 clock
        answer <- within (endingOf supervisor killed)
        (answer,) <$> tryTakeMVar read'
    (recordedLate, unrecorded, killedAtOnce)
        @?= (Just (Left Terminate), Just (Right (ExitFailure (-15))), (Just (Right (ExitFailure (-9))), Nothing))
  where
    frozenClock :: IO (IO MonotonicTime, MVar ())
    frozenClock = do
        read' <- newEmptyMVar
        pure (MonotonicTime 0 <$ tryPutMVar read' (), read')

    endingOf :: Supervisor -> FilePath -> IO (Either InterruptingSignal ExitCode)
    endingOf supervisor executable =
        either (\(Interruption signal) -> Left signal) Right
            <$> try (startChild supervisor KilledAtOnce (proc executable []) >>= awaitChild supervisor . snd)

-- | A guard's successful exit gives no suite result, even after it acknowledged the start.
missingGuardReport :: Assertion
missingGuardReport = withBase $ \base -> exclusively $ do
    let executable = base </> "guard"
        install reply = standIn executable (["dd bs=1 count=1 >/dev/null 2>&1"] <> reply <> ["exit 0"])
    supervisor <- newGuardedSupervisor (pure executable)
    let start = startChild supervisor KilledAtOnce (proc "/bin/sh" ["-c", "exit 17"])
    install []
    failedStart <- within (try @GuardFailure start)
    case failedStart of
        Just (Left GuardFailure) -> pure ()
        _ -> assertFailure "expected the missing reply to fail the start"
    install ["printf A >&0"]
    (_, child) <- within start >>= maybe (assertFailure "expected an acknowledged start") pure
    failedWait <- within (try @GuardFailure (awaitChild supervisor child))
    case failedWait of
        Just (Left GuardFailure) -> pure ()
        _ -> assertFailure "expected the missing report to fail the wait"

-- | A guard withholds its reply until the test has tried to end all the groups.
guardStarting :: Assertion
guardStarting = withBase $ \base -> withStandInPipes base "starting" $ \pipes -> exclusively $ do
    let executable = base </> "guard"
        check :: String
        check = "use IO::Select; IO::Select->new(\\*STDIN)->can_read(0) or exit 1; sysread(STDIN, my $request, 1); exit ($request ne q{K});"
    standIn executable (["dd bs=1 count=1 >/dev/null 2>&1"] <> blockingLines "starting" pipes <> ["/usr/bin/perl -e " <> quoted check <> " && printf A >&0"])
    supervisor <- newGuardedSupervisor (pure executable)
    done <- newEmptyMVar
    _ <- forkIO $ try @SomeException (startChild supervisor KilledAtOnce (proc "/bin/true" []) >>= endChild supervisor . snd) >>= putMVar done
    started <- startedWithin pipes
    stopped <- within (endChildren supervisor)
    pipesReleased pipes
    result <- within (takeMVar done)
    (started, stopped) @?= (Just "starting", Just ())
    fmap (either (Left . show) Right) result @?= Just (Right ())

{- | A failed command leaves a process outside its group that holds the command's standard error.
For each reading of the supervisor's clock, that process writes a line there, and the reading waits for the write, so every read of the pipe gives bytes.
Each reading shows four tenths of a second more than the one before.
The reads still end at the first reading a second or more after their start, the fourth one, and the command's status comes back while the process still holds the pipe.
The relayed end holds the command's line and the three lines that the reads took, and the test keeps it out of its own standard error.
-}
filledError :: Assertion
filledError = withBase $ \base -> withStandInPipes base "writer" $ \pipes -> exclusively $ do
    let executable = base </> "stand-in"
    standIn executable (lateWriterLines pipes <> ["printf 'the stand-in failed\\n' >&2", "exit 1"])
    readings <- newIORef (0 :: Word64, [] :: [Maybe String])
    (result, relayed) <- capturingStandardError (base </> "relayed") . bracket (openFd (pipesRelease pipes) WriteOnly defaultFileFlags{cloexec = True} >>= fdToHandle) hClose $ \requests -> do
        let clock :: IO MonotonicTime
            clock = do
                hPutStrLn requests "write" >> hFlush requests
                answer <- within (hGetLine (pipesStartEnd pipes))
                atomicModifyIORef' readings (\(time, answers) -> ((time + 400000000, answer : answers), MonotonicTime time))
        supervisor <- newSupervisorWith 0 clock
        within (diagnosedText supervisor KilledAtOnce (proc executable []))
    pipesReleased pipes
    ended <- endedWithin pipes
    (_, answers) <- readIORef readings
    (result, relayed, answers, ended) @?= (Just (ExitFailure 1, ""), "the stand-in failed\nlate line\nlate line\nlate line\n", replicate 4 (Just "written"), True)

{- | Runs the action with the process's standard error in this file, and gives what the action wrote there.
The file's end closes on exec, and so does the kept end of the standard error that the action's end puts back.
-}
capturingStandardError :: FilePath -> IO a -> IO (a, ByteString.ByteString)
capturingStandardError path action = do
    let kept :: IO Fd
        kept = dup stdError >>= \saved -> saved <$ setFdOption saved CloseOnExec True
    value <-
        bracket kept (\saved -> dupTo saved stdError >> closeFd saved) $ \_ ->
            bracket (openFd path WriteOnly defaultFileFlags{creat = Just 0o600, cloexec = True}) closeFd (\file -> dupTo file stdError >> action)
    (value,) <$> ByteString.readFile path

{- | The line of a stand-in that leaves a process in a group of its own and goes on once that process moved there.
The process keeps the stand-in's standard error and the liveness pipe, and neither the stand-in's standard output nor its group.
For each line of the release pipe, it writes a line to that standard error and then a line to the start pipe, until the release pipe ends.
-}
lateWriterLines :: StandInPipes -> [String]
lateWriterLines pipes = ["/usr/bin/perl -e " <> quoted writer <> " " <> quoted (pipesStart pipes) <> " < " <> quoted (pipesRelease pipes) <> " > /dev/null 3> " <> quoted (pipesAlive pipes)]
  where
    writer :: String
    writer =
        unlines
            [ "my ($answers) = @ARGV;"
            , "pipe(my $ready, my $moved) or die;"
            , "my $child = fork; die unless defined $child;"
            , "if ($child) { close $moved; <$ready> or die; exit 0; }"
            , "close $ready; setpgrp(0, 0) or die; print $moved \"ready\\n\"; close $moved;"
            , "$SIG{PIPE} = 'IGNORE'; open(my $answer, '>', $answers) or die;"
            , "while (<STDIN>) { syswrite(STDERR, \"late line\\n\"); syswrite($answer, \"written\\n\"); }"
            ]

-- | The platform's numbers of the signals equal the numbers that the core reports in an exit status.
signalNumbers :: Assertion
signalNumbers = map (fromIntegral . platformSignal) [minBound .. maxBound] @?= map signalNumber [minBound .. maxBound :: InterruptingSignal]

{- | A registered plugin library in a directory whose name holds a semicolon, which the interpreter links below a temporary directory for the rest of the program.
The program then runs a suite that notes the linked path and blocks.
The test takes the write permission from the temporary directory, so its removal fails, and the record ends the suite's wait.
The program's answer still names the signal, and the test then removes the temporary directory itself.
-}
linkedLibrary :: Assertion
linkedLibrary = withBase $ \base -> withStandInPipes base "suite" $ \pipes -> exclusively $ do
    let compiler = base </> "ghc"
        library = base </> "lib;plugin"
        suite = base </> "suite"
        noted = base </> "linked"
        location = PluginLocation (base </> "db") (UnitId "infector-plugin-0-inplace")
        program :: Waited (Either Text.Text FilePath) -> Program (Maybe InterruptingSignal)
        program linked = case linked of
            Answered (Right path) -> waited Just (const Nothing) <$> request (suiteRunStep (SuiteRun suite [path] base Map.empty (base </> "trace")) (outputsIn base) id)
            _ -> pure Nothing
    createDirectory library
    ByteString.writeFile (library </> "libHSinfector-plugin-0-inplace-ghc9.14.2" <.> (if os == "darwin" then "dylib" else "so")) ""
    standIn compiler [infoOutput base]
    standIn (base </> "ghc-pkg") ["printf '%s\\n' " <> quoted (unlines ["name: infector-plugin", "version: 0", "id: infector-plugin-0-inplace", "key: infector-plugin-0-inplace", "dynamic-library-dirs: " <> library, "hs-libraries: HSinfector-plugin-0-inplace"])]
    standIn suite (("printf '%s\\n' \"$1\" > " <> quoted noted) : blockingLines "suite" pipes)
    supervisor <- newSupervisor
    temporary <- newEmptyMVar
    let interrupt = do
            directory <- takeDirectory . takeDirectory . takeWhile (/= '\n') <$> readFile noted
            putMVar temporary directory
            setPermissions directory . setOwnerWritable False =<< getPermissions directory
            void (recordSignal supervisor Interrupt)
        answer = either (Left . Text.unpack) (Right . waited Just id) <$> interpretProjectWithin supervisor (request (RegisteredPluginLibrary base compiler location id) >>= program)
    (line, result, _) <- blockedWait answer pipes interrupt
    directory <- takeMVar temporary
    setPermissions directory . setOwnerWritable True =<< getPermissions directory
    removeDirectoryRecursive directory
    (line, result) @?= (Just "suite", Right (Just Interrupt))
