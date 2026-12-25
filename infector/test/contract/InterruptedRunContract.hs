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
Infector then waits to write the run's line, and the record is on disk before the signal, so the run counts.
The next run's stand-in waits as well, since infector may start that run once the test drains its standard error and before its handler records the signal.
The record then ends that run, so the next mutant stays pending.
No event announces the record, so the wait for it polls the journal until the record arrives or the wait's bound passes.

Each interrupted run must end by its signal with the core's lines for the interruption at the end of its standard error.
The journal must hold the records of exactly the runs that ended before the signal.
The run's standard error must reach its end, which shows that no process still writes to it.
The same command then completes with the report of a campaign that nothing interrupted.

When @SIGKILL@ reaches infector alone, no handler can write the interruption lines or a report.
The test checks that the held group still ends before it drains standard error.
-}
module InterruptedRunContract (interruptedRunTests) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import ExactEnvironment (Interruptible (interruptibleDrain, interruptibleEnded, interruptibleError, interruptibleFill, interruptibleProcess), Run (runStandardError), StartingSignals (DefaultSignals, IgnoredChildSignal, IgnoredHangup, IgnoredTermination))
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (CInt))
import GHC.Clock (getMonotonicTime)
import Infector.Adapter.Supervisor (platformSignal)
import Infector.Core.CommandLine (JournalUse (ReuseJournal))
import Infector.Core.ExitStatus (ExitStatus (Interrupted))
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Terminate), signalName, signalNumber)
import Infector.Core.Pipeline (InterruptionPoint (BeforeMutantRuns, DuringMutantRuns), RunOutcome (CampaignInterrupted), outcomeExit, projectLockWaitLine, standardErrorBytes)
import Infector.Core.Report (Report (Report), ReportedMutant (ReportedMutant), encodeStrykerReport, summaryLine)
import Infector.Core.Result (MutantStatus (NotReached, Pending), summarize)
import Infector.Core.Workspace (JournalLine (JournalEntry), decodeJournal)
import Infector.Protocol.Manifest (MutantRecord, mutantRecordId)
import Infector.Protocol.SourceText (sourceText)
import InfectorRun (runInfector, runInfectorInterruptible)
import InterpreterTree (expectedBytes)
import StandInPipes (StandInPipes (pipesReleased), awaited, blockingLines, endedWithin, holdingLines, notedWithin, quoted, startChildren, startedWithin, withStandInPipes, within)
import System.Directory (doesFileExist, doesPathExist, getPermissions, renameFile, setOwnerWritable, setPermissions)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath ((</>))
import System.Posix.IO (OpenFileFlags (cloexec), OpenMode (ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Signals (sigKILL, signalProcess, signalProcessGroup)
import System.Posix.Types (Fd (Fd))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))
import WholeRunContract (
    Held (heldStarted),
    Project (projectBin, projectDirectory, projectExpect, projectReport, projectRoot),
    Scenario (scenarioEnvironment),
    campaignArguments,
    completesWithReport,
    describeEnd,
    digitsOf,
    endsWith,
    heldCampaign,
    journalMutants,
    layoutPath,
    layoutSource,
    logOf,
    openParallel,
    parallelScenario,
    pipesOf,
    prepare,
    reportIs,
    reportWith,
    runEvents,
    standardScenario,
    stopCampaignAt,
    suiteRecord,
    withProject,
    writeScript,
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
            <> [ testCase "takes another signal within a second of the first as the same interruption, which still writes its lines and both reports and ends by the first signal" (repeatedDelivery infector)
               , testCase "ends by a second signal at once when it comes a second after the first, while the lines of the first one wait for a full standard error, and leaves no process" (secondSignal infector)
               , testCase "gives cabal's group SIGTERM first, and SIGKILL once two seconds passed when the group outlives SIGTERM" (cabalAfterGrace infector)
               , testCase "ends cabal's group that outlives SIGTERM at once for a second signal a second after the first" (cabalSecondSignal infector)
               , testCase "writes the native and the Stryker report of an interruption among the mutants' runs with each mutant left pending" (pendingReports infector)
               , testCase "completes a campaign that a signal reaches after its last run, with the lines and the report of a completed campaign, and then ends by that signal" (lateSignal infector)
               , testCase "ends a read of Git at the first signal while a process outside Git's group still holds its output" (heldGitOutput infector)
               , testCase "ends the children in Git's group when Git exits and keeps the failed lookup" (finishedGit infector)
               , testCase "ends by the signal that interrupts the plugin's build also when the removal of the build's attempt fails" (unremovableAttempt infector)
               , testCase "keeps a hang-up signal that it inherited as ignored, and completes" (ignoredSignal infector IgnoredHangup Hangup)
               , testCase "keeps a termination signal that it inherited as ignored, and completes" (ignoredSignal infector IgnoredTermination Terminate)
               , testCase "takes the end of each child that it starts while it inherited the child signal as ignored, and completes" (ignoredChildSignal infector)
               , testGroup
                    "SIGKILL to infector alone"
                    [ testCase "ends Cabal's group during a build and leaves no report" (killedAlone infector "cabal" [] (\_ _ -> pure ()))
                    , testCase "ends the suite's group during a baseline and leaves no report" (killedAlone infector "baseline" [] (\_ _ -> pure ()))
                    , testCase "ends Git's group during a lookup and leaves no report" (killedAlone infector "git" ["--since", "HEAD"] blockingGit)
                    ]
               , testGroup
                    "--jobs 2 with two waiting runs, a finished run, and a mutant still to run"
                    [ testCase "SIGINT to infector alone ends both groups, starts no further run, reports the rest as pending, and a serial resume measures only the rest" (parallelCut infector (Just Interrupt))
                    , testCase "SIGKILL to infector alone ends both groups, starts no further run, and a serial resume measures only the rest" (parallelCut infector Nothing)
                    ]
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

{- | Infector's standard error up to its end, which arrives once no process holds the socket pair's writing end.
The case fails when the end doesn't arrive before the wait's bound passes, since a process that outlived infector still holds it then.
-}
drained :: Interruptible -> IO ByteString
drained = awaited "infector's standard error to end" . interruptibleDrain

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
    (scenario, measured@(Measured statuses first second)) <- prepared infector project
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
        BetweenRuns -> withStandInPipes (projectExpect project) second (const (held first True))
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
            interruptedWith signal (DuringMutantRuns ReuseJournal (summarize [status | (_, status, _) <- cut]) 2) run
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

{- | Waits until the journal holds this many complete records, and fails the case once the wait's bound passed.
No event announces a record, so the wait polls the journal, a tenth of a millisecond apart at first and ten milliseconds apart at most.
-}
awaitRecords :: Project -> Int -> IO ()
awaitRecords project count = awaited (show count <> " records in the journal") (go 100)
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

{- | Waits a second, which spaces the next signal from an effect of the first signal that the test already observed.
That effect came after infector recorded the first signal, so a signal after the wait comes a second or more after the record.
The observed effect orders the two signals, and the wait only spaces them.
-}
aSecondLater :: IO ()
aSecondLater = threadDelay 1000000

{- | The first signal arrives while the first mutant's run waits and infector's standard error is full, so infector waits to write its lines.
The first signal is the termination signal, whose default action would end infector before the stand-in's group, so the group's end shows that infector recorded the signal.
The interrupt follows at once, as a parent that passes on the terminal's signal sends it, and belongs to the same interruption.
Infector then writes both reports and its lines once the test drains its standard error, and it ends by the termination signal.
-}
repeatedDelivery :: FilePath -> Assertion
repeatedDelivery infector = withProject $ \project -> do
    (scenario, measured@(Measured _ first _)) <- prepared infector project
    let stryker = projectRoot project </> "out" </> "stryker.json"
        arguments = campaignArguments project <> ["--report", "stryker=" <> stryker]
    run <- withStandInPipes (projectExpect project) first $ \pipes ->
        runInfectorInterruptible
            DefaultSignals
            ( \started -> do
                _ <- startedWithin pipes
                interruptibleFill started
                send Alone Terminate started
                endedWithin pipes >>= assertBool "expected the held stand-in's group to end after the first signal"
                send Alone Interrupt started
                drained started
            )
            infector
            (projectRoot project)
            (projectDirectory project)
            arguments
            (scenarioEnvironment scenario)
    cut <- cutStatuses [] measured
    interruptedWith Terminate (DuringMutantRuns ReuseJournal (summarize [status | (_, status, _) <- cut]) 2) run
    reportWith (Just (Interrupted Terminate)) project ["layout-test"] cut
    doesFileExist stryker >>= (@?= True)

{- | The first signal arrives while the first mutant's run waits and infector's standard error is full, so infector waits to write its lines.
The first signal is the termination signal, whose default action would end infector before the stand-in's group, so the group's end shows that infector recorded the signal.
The interrupt comes a second after the group's end and ends infector by that signal at once.
The test drains infector's standard error only after infector ended.
A drain right after the interrupt would let infector write its lines and end by the first signal before the interrupt's handler ran.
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
        aSecondLater
        send Alone Interrupt started
        interruptibleEnded started >>= assertBool "expected infector to end at the second signal while its lines still wait" . isJust
        drained started

{- | A signal after the last mutant's run, which no request that waits notices.
The test fills infector's standard error while the last run waits, releases the run, and signals once the journal holds that run's record.
Infector then waits to write that run's line, after its last request that waits.
The campaign completes with the lines and the report of a campaign that nothing interrupted, and infector then ends by the signal.
-}
lateSignal :: FilePath -> Assertion
lateSignal infector = withProject $ \project -> do
    (scenario, Measured statuses _ second) <- prepared infector project
    run <- withStandInPipes (projectExpect project) second $ \pipes ->
        runInfectorInterruptible
            DefaultSignals
            ( \started -> do
                startedWithin pipes >>= (@?= Just second)
                interruptibleFill started
                pipesReleased pipes
                endedWithin pipes >>= assertBool "expected the last mutant's run to end once released"
                awaitRecords project 2
                send Alone Interrupt started
                drained started
            )
            infector
            (projectRoot project)
            (projectDirectory project)
            (campaignArguments project)
            (scenarioEnvironment scenario)
    endsWith (ExitFailure (negate (signalNumber Interrupt))) run
    let completed = encodeUtf8 (summaryLine (summarize [status | (_, status, _) <- statuses]))
    assertBool ("expected the lines of a completed campaign, but " <> describeEnd run) (completed `ByteString.isInfixOf` runStandardError run && not ("interrupted by" `ByteString.isInfixOf` runStandardError run))
    reportIs project ["layout-test"] statuses

{- | The Git stand-in writes a plausible commit and exits with a failure.
Two children hold its output open until the guard ends the group.
The failure must still reach the campaign.
-}
finishedGit :: FilePath -> Assertion
finishedGit infector = withProject $ \project -> do
    (scenario, _) <- prepared infector project
    run <- withStandInPipes (projectExpect project) "git" $ \pipes -> do
        writeScript (projectBin project </> "git") (startChildren "git" pipes <> ["echo 0123456789012345678901234567890123456789", "exit 17"])
        runInfectorInterruptible
            DefaultSignals
            ( \started -> do
                startedWithin pipes >>= (@?= Just "git")
                endedWithin pipes >>= assertBool "expected Git's children to end when Git exited"
                drained started
            )
            infector
            (projectRoot project)
            (projectDirectory project)
            (campaignArguments project <> ["--since", "HEAD"])
            (scenarioEnvironment scenario)
    endsWith (ExitFailure 64) run
    runStandardError run @?= "infector: can't resolve the Git commit HEAD\n"

{- | A campaign with @--since@, whose Git stand-in ends at once and leaves a process of a group of its own that holds Git's standard output.
The test signals once the stand-in started that process, so infector waits for Git's output or for Git's end then.
Infector ends at the first signal before the first mutant ran, and the process outside Git's group stays until the test releases it.
-}
heldGitOutput :: FilePath -> Assertion
heldGitOutput infector = withProject $ \project -> do
    (scenario, _) <- prepared infector project
    run <- withStandInPipes (projectExpect project) "git" $ \pipes -> do
        writeScript (projectBin project </> "git") (holdingLines "git" (projectExpect project </> "git-written") False pipes)
        runInfectorInterruptible
            DefaultSignals
            (\started -> startedWithin pipes >>= (@?= Just "git") >> send Alone Interrupt started >> drained started)
            infector
            (projectRoot project)
            (projectDirectory project)
            (campaignArguments project <> ["--since", "HEAD"])
            (scenarioEnvironment scenario)
    interruptedWith Interrupt BeforeMutantRuns run

{- | SIGINT while cabal builds the bundled plugin into its attempt, where the cabal stand-in left a directory that the removal of the attempt can't empty.
The failed removal leaves the interruption alone: infector ends by the signal with the line of an interruption before the first mutant ran.
The test then makes that directory writable again, so the per-test root goes.
-}
unremovableAttempt :: FilePath -> Assertion
unremovableAttempt infector = withProject $ \project -> do
    (scenario, _) <- prepared infector project
    let recorded = projectExpect project </> "attempt"
        campaignCabal = projectBin project </> "campaign-cabal"
    renameFile (projectBin project </> "cabal") campaignCabal
    run <- withStandInPipes (projectExpect project) "plugin" $ \pipes -> do
        writeScript (projectBin project </> "cabal") (provisioningCabal campaignCabal recorded pipes)
        runInfectorInterruptible
            DefaultSignals
            (\started -> startedWithin pipes >>= (@?= Just "plugin") >> send Alone Interrupt started >> drained started)
            infector
            (projectRoot project)
            (projectDirectory project)
            ["run", "--report", "json=" <> projectReport project]
            (("XDG_CACHE_HOME", projectRoot project </> "cache") : scenarioEnvironment scenario)
    attempt <- takeWhile (/= '\n') <$> readFile recorded
    getPermissions (attempt </> "locked") >>= setPermissions (attempt </> "locked") . setOwnerWritable True
    interruptedWith Interrupt BeforeMutantRuns run

{- | A cabal stand-in for the provision of the bundled plugin, which hands every other command to the campaign's cabal stand-in without @XDG_CACHE_HOME@.
It names GHC 9.14.2 with cabal 3.18.2.0 and a tag of the binary interface, so infector provisions the bundled plugin.
Its build of the plugin records its working directory, the attempt, and leaves a directory there without write permission, whose file no removal can take.
It then blocks as 'blockingLines' says.
-}
provisioningCabal :: FilePath -> FilePath -> StandInPipes -> [String]
provisioningCabal campaignCabal recorded pipes =
    [ "PATH=/usr/bin:/bin"
    , "if [ \"$1\" = path ]; then"
    , "  printf '%s\\n' " <> quoted "{\"cabal-version\":\"3.18.2.0\",\"compiler\":{\"id\":\"ghc-9.14.2\",\"path\":\"/nonexistent/ghc\",\"abi-tag\":\"stand-in\"}}"
    , "  exit 0"
    , "fi"
    , "case \"$1\" in --config-file=*) ;; *) exec /usr/bin/env -u XDG_CACHE_HOME " <> quoted campaignCabal <> " \"$@\" ;; esac"
    , "pwd -P > " <> quoted recorded
    , "mkdir locked && : > locked/file && chmod 500 locked || exit 212"
    ]
        <> blockingLines "plugin" pipes

-- | A run that starts with the child signal ignored, whose children the kernel would otherwise reap on its own, completes as a run with the default disposition does.
ignoredChildSignal :: FilePath -> Assertion
ignoredChildSignal infector = withProject $ \project -> do
    (scenario, Measured statuses _ _) <- prepared infector project
    run <- runInfectorInterruptible IgnoredChildSignal drained infector (projectRoot project) (projectDirectory project) (campaignArguments project) (scenarioEnvironment scenario)
    completesWithReport (ExitFailure 1) run
    reportIs project ["layout-test"] statuses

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
It also ends before ten seconds passed after the marker's line, which the case measures on the wall clock, since infector counts the grace on its own clock.
The run then ends as any interruption before the mutants' runs does.
-}
cabalAfterGrace :: FilePath -> Assertion
cabalAfterGrace infector = do
    run <- withOutlivingCabal infector $ \pipes marker started -> do
        _ <- startedWithin pipes
        sent <- getMonotonicTime
        send Alone Interrupt started
        notedWithin marker >>= (@?= Just ["term"])
        noted <- getMonotonicTime
        endedWithin pipes >>= assertBool "expected cabal's group to end"
        ended <- getMonotonicTime
        assertBool
            ("expected cabal's group to end no sooner than two seconds after the signal and before ten seconds after the marker's line, but it ended " <> show (ended - sent) <> " s after the signal and " <> show (ended - noted) <> " s after the line")
            (ended - sent >= 2 && ended - noted < 10)
        drained started
    interruptedWith Interrupt BeforeMutantRuns run

{- | A second signal a second after the note of the first signal's @SIGTERM@, while cabal's group outlives that @SIGTERM@ in its grace of two seconds.
Infector ends by the second signal at once and never ends cabal's group after the grace.
The group's end thus shows that the second signal sent it @SIGKILL@.
-}
cabalSecondSignal :: FilePath -> Assertion
cabalSecondSignal infector = do
    run <- withOutlivingCabal infector $ \pipes marker started -> do
        _ <- startedWithin pipes
        send Alone Terminate started
        notedWithin marker >>= (@?= Just ["term"])
        aSecondLater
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
    interruptedWith Interrupt (DuringMutantRuns ReuseJournal (summarize [status | (_, status, _) <- cut]) 2) run
    reportWith (Just (Interrupted Interrupt)) project ["layout-test"] cut
    source <- maybe (assertFailure "expected the layout's source text") pure (sourceText layoutSource)
    record <- suiteRecord project "layout-test"
    expected <- either (assertFailure . show) pure (encodeStrykerReport (Map.singleton path source) (Report (Map.singleton "layout:test:layout-test" record) (Map.singleton path [ReportedMutant mutant status | (mutant, status, _) <- cut])))
    expectedBytes stryker >>= (@?= expected)
    assertBool "expected a pending mutant in the Stryker report" ("\"status\": \"Pending\"" `ByteString.isInfixOf` expected)

-- | A forced stop before the first mutant leaves no journal entry, and a later campaign can still complete.
killedAlone :: FilePath -> String -> [String] -> (Project -> StandInPipes -> IO ()) -> Assertion
killedAlone infector key extra setup = withProject $ \project -> do
    (scenario, Measured statuses _ _) <- prepared infector project
    let arguments = campaignArguments project
        environment = scenarioEnvironment scenario
    withStandInPipes (projectExpect project) key $ \pipes -> do
        setup project pipes
        stopCampaignAt infector project scenario (arguments <> extra) key pipes
    journalRecords project >>= (@?= [])
    rerun <- runInfector infector (projectRoot project) (projectDirectory project) arguments environment
    completesWithReport (ExitFailure 1) rerun
    reportIs project ["layout-test"] statuses

{- | Signal infector alone while the first and third mutants wait under @--jobs 2@.
The journal holds the second mutant's record and the fourth mutant has yet to run.
Both waiting groups end without a release, no further run starts, and the second mutant keeps its record.
After @SIGINT@, the report holds the second mutant's status and every other mutant as pending.
After @SIGKILL@, no report exists.
A later campaign without @--jobs@ then measures only the three other mutants.
-}
parallelCut :: FilePath -> Maybe InterruptingSignal -> Assertion
parallelCut infector stop = withProject $ \project -> do
    (scenario, statuses, (first, second, third, fourth)) <- parallelScenario project "0"
    _ <- prepare infector project scenario
    let arguments = campaignArguments project
    run <- heldCampaign infector project scenario (arguments <> ["--jobs", "2"]) [first, second, third] $ \held -> do
        openParallel project held first second third
        maybe (signalProcess sigKILL . interruptibleProcess) (send Alone) stop (heldStarted held)
        for_ [first, third] $ \key -> pipesOf held key >>= endedWithin >>= assertBool ("expected the group of " <> key <> " to end without a release")
    journalMutants project >>= (@?= [second])
    events <- runEvents project
    assertBool ("expected no run of " <> fourth <> " after the stop") (null [() | ("start", key, _) <- events, key == fourth])
    path <- layoutPath
    case stop of
        Just signal -> do
            let cut = [if digitsOf path mutant == second then entry else (mutant, Pending, []) | entry@(mutant, _, _) <- statuses]
            interruptedWith signal (DuringMutantRuns ReuseJournal (summarize [status | (_, status, _) <- cut]) 4) run
            reportWith (Just (Interrupted signal)) project ["layout-test"] cut
        Nothing -> do
            endsWith (ExitFailure (negate (fromIntegral sigKILL))) run
            doesPathExist (projectReport project) >>= (@?= False)
    rerun <- runInfector infector (projectRoot project) (projectDirectory project) arguments (scenarioEnvironment scenario)
    completesWithReport (ExitFailure 1) rerun
    reportIs project ["layout-test"] statuses
    assertBool (describeEnd rerun) ("infector: the journal decides 1 of the 4 mutants to measure\n" `ByteString.isInfixOf` runStandardError rerun)
    logOf project "layout-test" >>= (@?= replicate 4 "baseline" <> [second] <> replicate 2 "baseline" <> [first, third, fourth])

-- | The Git stand-in waits in the same group as its two children.
blockingGit :: Project -> StandInPipes -> IO ()
blockingGit project pipes = writeScript (projectBin project </> "git") (blockingLines "git" pipes)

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
