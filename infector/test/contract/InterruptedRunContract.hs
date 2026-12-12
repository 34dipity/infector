{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Whole runs of @infector run@ that a real signal interrupts, on the simulated project of the module "WholeRunContract" with its stand-ins.
Each run starts through 'runInfectorInterruptible', so infector leads a process group of its own, and the test signals only infector or that group.
Infector starts every child in a group of its own, so a signal to infector's group reaches infector alone too.

The test holds a stand-in through the named pipes of the module "StandInPipes" while cabal, a baseline, or a mutant's run waits.
It thus signals at a known point and knows without a clock that the stand-in's group ended.
Before the project's lock, the test holds the lock itself and signals once infector's line about the wait arrives.
Between two runs of mutants, the test fills infector's standard error while the first run waits, releases the run, and signals once the journal holds the run's record.
Infector then waits to write the run's line, and the record is on disk before the signal, so the run counts and the next one never starts.
No event announces the record, so the wait for it polls the journal until the record arrives or ten seconds pass.

Each interrupted run must end by its signal with the core's lines for the interruption at the end of its standard error.
The journal must hold the records of exactly the runs that ended before the signal.
The run's standard error must reach its end, which shows that no process still writes to it.
The same command then completes with the report of a campaign that nothing interrupted.
-}
module InterruptedRunContract (interruptedRunTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Kind (Type)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import ExactEnvironment (Interruptible (interruptibleDrain, interruptibleError, interruptibleFill, interruptibleProcess), Run (runStandardError), StartingSignals (DefaultSignals, IgnoredHangup, IgnoredTermination))
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (CInt))
import GHC.Clock (getMonotonicTime)
import Infector.Adapter.Supervisor (platformSignal)
import Infector.Core.ExitStatus (ExitStatus (Interrupted))
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Terminate), signalName, signalNumber)
import Infector.Core.Pipeline (InterruptionPoint (BeforeMutantRuns, DuringMutantRuns), RunOutcome (CampaignInterrupted), outcomeExit, projectLockWaitLine, standardErrorBytes)
import Infector.Core.Report (Report (Report), ReportedMutant (ReportedMutant), encodeStrykerReport)
import Infector.Core.Result (MutantStatus (NotReached, Pending), summarize)
import Infector.Core.Workspace (JournalLine (JournalEntry), decodeJournal)
import Infector.Protocol.Manifest (MutantRecord, mutantRecordId)
import Infector.Protocol.SourceText (sourceText)
import InfectorRun (runInfector, runInfectorInterruptible)
import InterpreterTree (expectedBytes)
import StandInPipes (StandInPipes (pipesReleased), endedWithin, notedWithin, startedWithin, withStandInPipes, within)
import System.Directory (doesFileExist, doesPathExist)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath ((</>))
import System.Posix.IO (OpenFileFlags (cloexec), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Signals (signalProcess, signalProcessGroup)
import System.Posix.Types (Fd (Fd))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import WholeRunContract (
    Project (projectDirectory, projectExpect, projectReport, projectRoot),
    Scenario (scenarioEnvironment),
    campaignArguments,
    completesWithReport,
    describeEnd,
    digitsOf,
    endsWith,
    journalMutants,
    layoutPath,
    layoutSource,
    prepare,
    reportIs,
    reportWith,
    standardScenario,
    suiteRecord,
    withProject,
 )

interruptedRunTests :: FilePath -> TestTree
interruptedRunTests infector =
    testGroup "whole runs that a signal interrupts" $
        [ testGroup
            (pointName point)
            [ testCase (Text.unpack (signalName signal) <> " " <> targetName target) (interruptedAt infector point signal target)
            | signal <- [minBound .. maxBound]
            , target <- [minBound .. maxBound]
            ]
        | point <- [minBound .. maxBound]
        ]
            <> [ testCase "ends by a second signal at once while the lines of the first one wait for a full standard error, and leaves no process" (secondSignal infector)
               , testCase "gives cabal's group SIGTERM first, and SIGKILL once two seconds passed when the group outlives SIGTERM" (cabalAfterGrace infector)
               , testCase "ends cabal's group that outlives SIGTERM at once for a second signal" (cabalSecondSignal infector)
               , testCase "writes the native and the Stryker report of an interruption among the mutants' runs with each mutant left pending" (pendingReports infector)
               , testCase "keeps a hang-up signal that it inherited as ignored, and completes" (ignoredSignal infector IgnoredHangup Hangup)
               , testCase "keeps a termination signal that it inherited as ignored, and completes" (ignoredSignal infector IgnoredTermination Terminate)
               ]

-- | Where the test interrupts a campaign.
type Point :: Type
data Point
    = ProjectLock
    | CabalBuild
    | BaselineRun
    | MutantRun
    | BetweenRuns
    deriving stock (Bounded, Enum, Eq)

pointName :: Point -> String
pointName point = case point of
    ProjectLock -> "while infector waits for the project's lock"
    CabalBuild -> "while cabal builds and captures the suites"
    BaselineRun -> "while a baseline runs"
    MutantRun -> "while the first mutant's run waits"
    BetweenRuns -> "between the first and the second mutant's run"

-- | Whom the test signals: infector alone, or the process group that infector leads.
type Target :: Type
data Target = Alone | Group
    deriving stock (Bounded, Enum)

targetName :: Target -> String
targetName target = case target of
    Alone -> "to infector alone"
    Group -> "to infector's process group"

-- | Sends the signal to infector or to its group.
send :: Target -> InterruptingSignal -> Interruptible -> IO ()
send target signal started = case target of
    Alone -> signalProcess (platformSignal signal) (interruptibleProcess started)
    Group -> signalProcessGroup (platformSignal signal) (interruptibleProcess started)

{- | Infector's standard error up to its end, which arrives once no process holds the pipe.
The case fails when the end doesn't arrive within ten seconds, since a process that outlived infector still holds it then.
-}
drained :: Interruptible -> IO ByteString
drained started = within (interruptibleDrain started) >>= maybe (assertFailure "expected infector's standard error to end within ten seconds") pure

-- | The standard scenario's mutants with their statuses and verdicts, and the digits of the two measured mutants in the order of their runs.
type Measured :: Type
data Measured = Measured [(MutantRecord, MutantStatus, [(Text, MutantStatus)])] String String

-- | Prepares the standard scenario in the project and gives its measured mutants.
prepared :: FilePath -> Project -> IO (Scenario, Measured)
prepared infector project = do
    path <- layoutPath
    (scenario, statuses) <- standardScenario project
    _ <- prepare infector project scenario
    case sortOn (mutantRecordId path) [mutant | (mutant, status, _) <- statuses, status /= NotReached] of
        [first, second] -> pure (scenario, Measured statuses (digitsOf path first) (digitsOf path second))
        _ -> assertFailure "expected two measured mutants"

-- | The statuses after a cut: each mutant of the journal keeps its own, each other measured mutant is pending, and the unreached one stays not-reached.
cutStatuses :: [String] -> Measured -> IO [(MutantRecord, MutantStatus, [(Text, MutantStatus)])]
cutStatuses decided (Measured statuses _ _) = do
    path <- layoutPath
    pure [if status == NotReached || digitsOf path mutant `elem` decided then entry else (mutant, Pending, []) | entry@(mutant, status, _) <- statuses]

{- | One interruption: the signal reaches infector or its group at the point, and the run then ends by the signal with the core's lines for that point.
The journal holds the records of exactly the runs that ended before the signal, and the native report holds every other measured mutant as pending.
No process of the held stand-in's group survives the signal.
The same command then completes with the report of a campaign that nothing interrupted.
-}
interruptedAt :: FilePath -> Point -> InterruptingSignal -> Target -> Assertion
interruptedAt infector point signal target = withProject $ \project -> do
    (scenario, measured@(Measured statuses first _)) <- prepared infector project
    let interrupt = runInfectorInterruptible DefaultSignals
        arguments = campaignArguments project
        environment = scenarioEnvironment scenario
        start action = interrupt action infector (projectRoot project) (projectDirectory project) arguments environment
        held key between = withStandInPipes (projectExpect project) key $ \pipes -> start $ \started -> do
            startedWithin pipes >>= (@?= Just key)
            if between
                then do
                    interruptibleFill started
                    pipesReleased pipes
                    ended <- endedWithin pipes
                    assertBool "expected the first mutant's run to end once released" ended
                    awaitRecords project 1
                    send target signal started
                else do
                    send target signal started
                    ended <- endedWithin pipes
                    assertBool "expected the held stand-in's group to end" ended
            drained started
    run <- case point of
        ProjectLock -> withProjectLock project . start $ \started -> do
            line <- within (Char8.hGetLine (interruptibleError started))
            line @?= Just (encodeUtf8 projectLockWaitLine)
            send target signal started
            (standardErrorBytes [projectLockWaitLine] <>) <$> drained started
        CabalBuild -> held "cabal" False
        BaselineRun -> held "baseline" False
        MutantRun -> held first False
        BetweenRuns -> held first True
    let decided = case point of
            BetweenRuns -> [first]
            _ -> []
    journaled <- journalRecords project
    journaled @?= decided
    case point of
        ProjectLock -> do
            interruptedWith signal BeforeMutantRuns run
            runStandardError run @?= standardErrorBytes (projectLockWaitLine : fst (outcomeExit (CampaignInterrupted signal BeforeMutantRuns)))
            doesPathExist (projectDirectory project </> "dist-infector") >>= (@?= False)
        _ | point `elem` [CabalBuild, BaselineRun] -> do
            interruptedWith signal BeforeMutantRuns run
            doesPathExist (projectReport project) >>= (@?= False)
        _ -> do
            cut <- cutStatuses decided measured
            interruptedWith signal (DuringMutantRuns (summarize [status | (_, status, _) <- cut]) 2) run
            reportWith (Just (Interrupted signal)) project ["layout-test"] cut
    rerun <- runInfector infector (projectRoot project) (projectDirectory project) arguments environment
    completesWithReport (ExitFailure 1) rerun
    reportIs project ["layout-test"] statuses

-- | Expects a run that the signal ended, whose standard error ends with the core's lines for an interruption at this point.
interruptedWith :: InterruptingSignal -> InterruptionPoint -> Run -> Assertion
interruptedWith signal point run = do
    endsWith (ExitFailure (negate (signalNumber signal))) run
    let expected = standardErrorBytes (fst (outcomeExit (CampaignInterrupted signal point)))
    assertBool ("expected the interruption's lines at the end, but " <> describeEnd run) (expected `ByteString.isSuffixOf` runStandardError run)

-- | The mutants of the journal's records in their order, where a missing journal holds none.
journalRecords :: Project -> IO [String]
journalRecords project = do
    present <- doesFileExist (journalPath project)
    if present then journalMutants project else pure []

journalPath :: Project -> FilePath
journalPath project = projectDirectory project </> "dist-infector/infector/journal.jsonl"

{- | Waits until the journal holds this many complete records, and fails the case after ten seconds.
No event announces a record, so the wait polls the journal, a tenth of a millisecond apart at first and ten milliseconds apart at most.
-}
awaitRecords :: Project -> Int -> IO ()
awaitRecords project count = within (go 100) >>= maybe (assertFailure ("expected " <> show count <> " records in the journal within ten seconds")) pure
  where
    go :: Int -> IO ()
    go pause = do
        present <- doesFileExist (journalPath project)
        lines' <- if present then decodeJournal <$> ByteString.readFile (journalPath project) else pure []
        unless (length [() | JournalEntry _ <- lines'] >= count) (threadDelay pause >> go (min 10000 (2 * pause)))

-- | Runs an action while the test holds the exclusive lock of the project's directory, as another campaign would.
withProjectLock :: Project -> IO a -> IO a
withProjectLock project action =
    bracket (openFd (projectDirectory project) ReadOnly defaultFileFlags{cloexec = True}) closeFd $ \descriptor -> do
        throwErrnoIfMinus1_ "lock the project" (flock descriptor exclusiveLock)
        action

foreign import capi unsafe "sys/file.h flock" flock :: Fd -> CInt -> IO CInt
foreign import capi unsafe "sys/file.h value LOCK_EX" exclusiveLock :: CInt

{- | The first signal arrives while the first mutant's run waits and infector's standard error is full, so infector waits to write its lines.
The first signal is the termination signal, whose default action would end infector before the stand-in's group, so the group's end shows that infector recorded the signal.
The second signal, the interrupt, then ends infector by that signal at once.
-}
secondSignal :: FilePath -> Assertion
secondSignal infector = withProject $ \project -> do
    (scenario, Measured statuses first _) <- prepared infector project
    let arguments = campaignArguments project
        environment = scenarioEnvironment scenario
    run <- withStandInPipes (projectExpect project) first $ \pipes ->
        runInfectorInterruptible DefaultSignals (secondAfter pipes) infector (projectRoot project) (projectDirectory project) arguments environment
    endsWith (ExitFailure (negate (signalNumber Interrupt))) run
    journalRecords project >>= (@?= [])
    rerun <- runInfector infector (projectRoot project) (projectDirectory project) arguments environment
    completesWithReport (ExitFailure 1) rerun
    reportIs project ["layout-test"] statuses
  where
    secondAfter :: StandInPipes -> Interruptible -> IO ByteString
    secondAfter pipes started = do
        _ <- startedWithin pipes
        interruptibleFill started
        send Alone Terminate started
        ended <- endedWithin pipes
        assertBool "expected the held stand-in's group to end after the first signal" ended
        send Alone Interrupt started
        drained started

{- | Runs the standard scenario while cabal's group outlives @SIGTERM@, as the module "WholeRunContract" lets the held cabal stand-in do.
The action gets the started run, the held stand-in's pipes, and the marker that notes each @SIGTERM@ of cabal's group.
The same command then completes with the report of a campaign that nothing interrupted.
-}
withOutlivingCabal :: FilePath -> (StandInPipes -> FilePath -> Interruptible -> IO ByteString) -> IO Run
withOutlivingCabal infector action = withProject $ \project -> do
    (scenario, Measured statuses _ _) <- prepared infector project
    let arguments = campaignArguments project
        environment = scenarioEnvironment scenario
        marker = projectExpect project </> "terminated-cabal"
    ByteString.writeFile (projectExpect project </> "outlives-cabal") ""
    run <- withStandInPipes (projectExpect project) "cabal" $ \pipes ->
        runInfectorInterruptible DefaultSignals (action pipes marker) infector (projectRoot project) (projectDirectory project) arguments environment
    doesPathExist (projectReport project) >>= (@?= False)
    rerun <- runInfector infector (projectRoot project) (projectDirectory project) arguments environment
    completesWithReport (ExitFailure 1) rerun
    reportIs project ["layout-test"] statuses
    pure run

{- | The first signal while cabal builds, whose group outlives @SIGTERM@.
The marker shows that the group got @SIGTERM@ first, and the group ends no sooner than two seconds after the signal, once it got @SIGKILL@.
The run then ends as any interruption before the mutants' runs does.
-}
cabalAfterGrace :: FilePath -> Assertion
cabalAfterGrace infector = do
    run <- withOutlivingCabal infector $ \pipes marker started -> do
        _ <- startedWithin pipes
        sent <- getMonotonicTime
        send Alone Interrupt started
        notedWithin marker >>= (@?= Just ["term"])
        endedWithin pipes >>= assertBool "expected cabal's group to end"
        ended <- getMonotonicTime
        assertBool ("expected cabal's group to end no sooner than two seconds after the signal, but it ended after " <> show (ended - sent) <> " s") (ended - sent >= 2)
        drained started
    interruptedWith Interrupt BeforeMutantRuns run

{- | A second signal while cabal's group outlives the first signal's @SIGTERM@.
Infector ends by the second signal at once and never ends cabal's group after the grace.
The group's end thus shows that the second signal sent it @SIGKILL@.
-}
cabalSecondSignal :: FilePath -> Assertion
cabalSecondSignal infector = do
    run <- withOutlivingCabal infector $ \pipes marker started -> do
        _ <- startedWithin pipes
        send Alone Terminate started
        notedWithin marker >>= (@?= Just ["term"])
        send Alone Interrupt started
        endedWithin pipes >>= assertBool "expected cabal's group to end at the second signal"
        drained started
    endsWith (ExitFailure (negate (signalNumber Interrupt))) run

{- | An interruption of the first mutant's run with both kinds of report requested.
Each report holds the two measured mutants as pending and the unreached one as not-reached, and the native one names the exit status of the signal.
-}
pendingReports :: FilePath -> Assertion
pendingReports infector = withProject $ \project -> do
    (scenario, measured@(Measured _ first _)) <- prepared infector project
    path <- layoutPath
    let stryker = projectRoot project </> "out" </> "stryker.json"
        arguments = campaignArguments project <> ["--report", "stryker=" <> stryker]
    run <- withStandInPipes (projectExpect project) first $ \pipes ->
        runInfectorInterruptible
            DefaultSignals
            ( \started -> do
                _ <- startedWithin pipes
                send Alone Interrupt started
                endedWithin pipes >>= assertBool "expected the held stand-in's group to end"
                drained started
            )
            infector
            (projectRoot project)
            (projectDirectory project)
            arguments
            (scenarioEnvironment scenario)
    cut <- cutStatuses [] measured
    interruptedWith Interrupt (DuringMutantRuns (summarize [status | (_, status, _) <- cut]) 2) run
    reportWith (Just (Interrupted Interrupt)) project ["layout-test"] cut
    source <- maybe (assertFailure "expected the layout's source text") pure (sourceText layoutSource)
    record <- suiteRecord project "layout-test"
    expected <- either (assertFailure . show) pure (encodeStrykerReport (Map.singleton path source) (Report (Map.singleton "layout:test:layout-test" record) (Map.singleton path [ReportedMutant mutant status | (mutant, status, _) <- cut])))
    expectedBytes stryker >>= (@?= expected)
    assertBool "expected a pending mutant in the Stryker report" ("\"status\": \"Pending\"" `ByteString.isInfixOf` expected)

{- | A run that starts with this signal ignored keeps it ignored.
The signal then changes nothing while the first mutant's run waits, and the run completes.
-}
ignoredSignal :: FilePath -> StartingSignals -> InterruptingSignal -> Assertion
ignoredSignal infector starting signal = withProject $ \project -> do
    (scenario, Measured statuses first _) <- prepared infector project
    run <- withStandInPipes (projectExpect project) first $ \pipes ->
        runInfectorInterruptible
            starting
            (\started -> startedWithin pipes >> send Alone signal started >> pipesReleased pipes >> drained started)
            infector
            (projectRoot project)
            (projectDirectory project)
            (campaignArguments project)
            (scenarioEnvironment scenario)
    completesWithReport (ExitFailure 1) run
    reportIs project ["layout-test"] statuses
