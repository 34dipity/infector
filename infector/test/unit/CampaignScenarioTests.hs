{-# LANGUAGE OverloadedStrings #-}

{- | Whole campaigns of @infector run@ in the model world, at unit speed.
Each scenario runs the real program in a world that checks every request's assumptions, and compares the outcome, the requests, and the world at the end.
-}
module CampaignScenarioTests (campaignScenarioTests) where

import CampaignWorld (
    Entry (Directory, RegularFile, SymbolicLink, Unreadable),
    Event (Appended, DrewRandom, InterruptedWait, MadeDirectories, MadeNewDirectory, RanCabal, RanSuite, ReadBytes, RefreshedLibrary, RemovedRuns, RemovedTemporary, ResolvedPath, Wrote, WroteDurably, WroteProgress),
    Interruption (Interruption),
    RunView (viewEnvironment, viewExecutable),
    SuiteAct (SuiteAct),
    World (worldCabal, worldCapacity, worldClock, worldDeadlines, worldDurations, worldEntries, worldEnvironment, worldInterruption, worldLog, worldOutputBytes, worldRandom, worldRoot, worldSuites, worldUnwritable, worldWaits),
    WorldCabal (cabalAbiTag, cabalAdded, cabalCaptureExtras, cabalEnding, cabalOutputs, cabalRemoved, cabalSession, cabalSuites),
    cabalSpelling,
    interfaceResponse,
    interpret,
    interruptAfter,
    requestCount,
    (</>),
 )
import Control.Exception (ErrorCall (ErrorCall), evaluate, try)
import Control.Monad (void)
import Data.ByteString qualified as ByteString
import Data.Either (fromLeft, fromRight)
import Data.Foldable (for_)
import Data.List (isInfixOf, isPrefixOf, sort, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word8)
import Infector.BundledPlugin (bundledPluginBuild)
import Infector.Core.BuildPlan (UnitId (UnitId), decodeBuildPlan)
import Infector.Core.CabalInvocation (CabalTestRequest (CabalTestRequest), cabalTestArguments, cabalTestCommands)
import Infector.Core.Campaign (packageShape)
import Infector.Core.CampaignFailure (
    CampaignFailure (
        AmbiguousPackageDescriptions,
        BaselineFailedIn,
        BuildFailedWithStatus,
        CabalDidNotStart,
        CabalKilledBy,
        CaptureFailed,
        CaptureWithRelativeExecutable,
        CaptureWithoutSuite,
        DuplicateCaptures,
        EnvironmentWithoutVariables,
        ForeignTracedName,
        MissingManifests,
        MissingPackageDescription,
        ModuleInternalError,
        PackageWithoutTestSuite,
        PathNotAbsolute,
        PathNotUnicode,
        RefusedSession,
        RunDirectoryExists,
        SuiteDidNotStart,
        SuiteWithoutCapture,
        UndecodablePlan,
        UnexpectedCaptureEntry,
        UnknownTracedMutant,
        UnreadableFile,
        UnresolvableCapture,
        UnusableRandomBytes,
        UnwritableFile
    ),
 )
import Infector.Core.CampaignProgram (Program, Step (AppendDurably, DirectoryEntries, MakeDirectories, ReadFileBytes, RegularFilesBelow, RemoveRuns, RunCabal, RunSuite, RunWithDeadline), SuiteOutputPaths (SuiteOutputPaths, suiteStandardError, suiteStandardOutput), capturedBytes, request, temporaryPath)
import Infector.Core.CaptureProtocol (RunId (RunId), cabalEnvironment, runIdOf, saltFromBytes, snapshotOf)
import Infector.Core.CaptureWrapper (CaptureDecision (WriteCapture), captureName, decideCapture)
import Infector.Core.CommandLine (JournalUse (ReuseJournal), UsageError (ConflictingReportDestination, EmptyValue, InvalidJobs, InvalidMinimumScore, MissingOption, MissingValue, NoCommand, RepeatedOption, ReportWithoutPath, UnexpectedArgument, UnitIdNotUnicode, UnknownCommand, UnknownOption, UnknownReportFormat))
import Infector.Core.EnvironmentChange (ResolutionFailure (StaleCapture))
import Infector.Core.ExitStatus (ExitStatus (BuildFailed, GatePassed, InconclusiveResults, Interrupted, UndetectedMutants), exitStatusCode)
import Infector.Core.InterfaceUsage (InterfaceUsage, readInterfaceUsage)
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Terminate), Waited (Answered), signalName)
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Core.Pipeline (InterruptionPoint (BeforeMutantRuns, DuringMutantRuns), RunOutcome (CampaignCompleted, CampaignInterrupted, CampaignStopped, UsageFailed), outcomeExit)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy))
import Infector.Core.Report (BaselineStatus (BaselineNotRun, BaselinePassed), ReportAnnotations (ReportAnnotations))
import Infector.Core.Result (MutantStatus (Duplicate, Ignored, Killed, NotActivated, NotReached, Pending, Survived), RunEnding (ExceededOutputLimit, Failed, Passed), RunObservation (RunObservation), Witness (Unwitnessed, Witnessed), renderMutantStatus, summarize, summaryCount)
import Infector.Core.RunCampaign (runCampaign)
import Infector.Core.SuiteRun (DeadlineRunEnding (RunEndedAs), SuiteRun (SuiteRun), outputLimitBytes)
import Infector.Core.Workspace (
    BaselineOutputPaths (BaselineOutputPaths),
    JournalLine (JournalEntry),
    JournalRecord (recordExecutable, recordMutant, recordNumber, recordObservation, recordRun, recordSuite),
    MutantRunPaths (mutantRunStandardOutput),
    baselineOutputPaths,
    decodeJournal,
    gitignoreContent,
    journalPath,
    mutantRunPaths,
    runDirectory,
    runsDirectory,
 )
import Infector.Protocol.BooleanProof (RuleScope (RuleScope), encodeRuleScope)
import Infector.Protocol.Digest (digestOf, renderDigest)
import Infector.Protocol.Manifest (IgnoreDirective (IgnoreDirective), Instrumentation (Instrumentation), Manifest (manifestOutcome, manifestPlugin, manifestSession, manifestUnit), ModuleOutcome (Instrumented, InternalError), PluginIdentity (PluginIdentity), encodeManifest, withIgnoreDirectives)
import Infector.Protocol.MutantIdentity (MutantId, parseSourcePath, renderMutantId, sourceSpan)
import Infector.Protocol.Path (parseAbsolutePath)
import Infector.Protocol.Session (
    SessionRejection (UnrepresentablePath),
    encodeSession,
    session,
    sessionDigest,
 )
import LayoutProject (
    Fixture (fixtureDigest, fixtureIds, fixtureLayout, fixtureOther, fixtureRecords, fixtureRun, fixtureSession),
    actsOf,
    arguments,
    completedReport,
    descriptionWith,
    doctestsExecutable,
    doctestsId,
    expectedReport,
    expectedReportWithRuns,
    fixture,
    groupedWorld,
    internalLibraryPlan,
    interruptedGroupedReport,
    interruptedReport,
    layoutSource,
    layoutWorld,
    manifestOf,
    mixedLibraryPlan,
    otherSource,
    planWith,
    projectWorld,
    reportWithAnnotations,
    root,
    runDirectoryOf,
    sessionFile,
    suiteArguments,
    suiteExecutable,
    suiteId,
    twoSuiteWorld,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

campaignScenarioTests :: TestTree
campaignScenarioTests =
    testGroup
        "campaign scenarios"
        [ testGroup
            "the model world"
            [ testCase "refuses cabal before the session file exists" cabalBeforeSession
            , testCase "refuses a suite run in a trace directory that an earlier run used, even an empty one, or that holds a name" reusedTraceDirectory
            , testCase "refuses a read of a path that no scenario put there" unknownRead
            , testCase "refuses a list of a directory that doesn't exist or is a regular file" missingListing
            , testCase "refuses a suite run whose trace directory differs from its INFECTOR_TRACE" mismatchedTrace
            , testCase "refuses a suite run with other arguments or another working directory than its capture" mismatchedRun
            , testCase "removes no entry for a run without one, and refuses a runs directory that doesn't exist" removalWithoutEntry
            , testCase "walks a link to a directory through its target and follows no link below it" linkedWalk
            , testCase "appends to a file and creates a missing one, answers false for a directory and an unwritable path, and refuses a missing parent" worldAppends
            , testCase "stops a program after this many requests with the world at that point, and finishes one that makes fewer" worldStop
            , testCase "ends a run with a deadline and without an active mutant at the output cap once its two output files together pass it by one byte" cappedRuns
            , testCase "refuses the size of an output file that no suite run wrote" $ do
                values <- either assertFailure pure fixture
                assertRefused "which no suite run wrote" (interpret (layoutWorld values) (capturedBytes (outputsBeside (root </> "run"))))
            ]
        , testGroup
            "completed campaigns"
            [ testCase "ends a campaign of a killed, a survived, a not-reached, and a not-activated mutant with the status 1 and the report" mixedCampaign
            , testCase "jobs keeps the serial results and reuses the journal across different limits" parallelCampaigns
            , testCase "jobs checks the suite of a dependent released by an inconclusive record before overlapping its run" parallelDependent
            , testCase "jobs records only the isolated confirmation of a timeout and repeats the provisional run after an interruption" parallelTimeout
            , testCase "jobs journals a confirmed timeout before a later detection and replays both without running the mutant" timeoutBeforeKill
            , testCase "uses the longer elapsed baseline for each active run in either measurement order" baselineDeadlines
            , testCase "bounds each run by the larger of the floor and the factor times the longer baseline, which default to five seconds and 3" optionDeadlines
            , testCase "repeats each named timeout option with its spelling in a replay command, and neither for a campaign without them" replayedTimeouts
            , testCase "repeats each --suite in a replay command" replayedSuites
            , testCase "ends a campaign of killed mutants alone with the status 0" allKilled
            , testCase "ends a campaign of inconclusive results alone with the status 2" onlyInconclusive
            , testCase "reports a mutant whose run floods its output as output-limit, with the status 2 and one such result in the report's summary" floodedMutant
            , testCase "changes the exit status across one third without measuring any mutant again" minimumScoreCampaign
            , testCase "preserves the status without score data or after an interruption" minimumScoreWithoutData
            , testCase "completes an empty selection without any suite launches" noMutant
            , testCase "replays cabal's prepended segment and removed variable in every suite run" replay
            , testCase "empties the journal, removes the earlier run, measures every mutant again, and keeps the session file's path in a second campaign with --fresh" freshCampaign
            , testCase "removes an earlier run that is a regular file or a symbolic link, and leaves the link's target" earlierRunsOfAnyKind
            , testCase "writes a report with a relative path below the project root, the working directory" relativeReport
            , testCase "takes the sources of the directories ., ./src, and ../shared by their canonical paths" sourceDirectorySpellings
            , testCase "starts every suite and writes the report with the spelling that cabal started the suite with" spelledRuns
            , testCase "matches a bin-file that links to the executable that cabal started, which no lexical rule can do" linkedBinFile
            , testCase "ends a campaign whose capture names a relative executable with that failure, before any canonical path after cabal" relativeExecutable
            , testCase "writes once to two targets of one path after the join with the root, and twice to two paths of one file" samePathTargets
            , testCase "removes the temporary file or link that an earlier write of a report left, and leaves the link's target alone" staleReportTemporary
            ]
        , testGroup
            "two suites"
            [ testCase "stops at the first failed baseline before starting another suite" $ do
                values <- either assertFailure pure fixture
                let world = twoSuiteWorld values [(Nothing, SuiteAct [] (Just (ExitedWith 1)))] (actsOf values)
                (outcome, after) <- campaign world arguments
                case outcome of
                    CampaignStopped (BaselineFailedIn suite (ExitedWith 1) _ _) -> suite @?= doctestsId
                    _ -> assertFailure (show outcome)
                [viewExecutable view | RanSuite view _ _ <- worldLog after] @?= [cabalSpelling root doctestsExecutable]
            , testCase "decides not-activated from a witness in one suite and none in the other, and runs no suite after a kill or outside the reach" twoSuites
            , testCase "ends a campaign with an unknown --suite after the dry run alone" unknownSuite
            , testCase "runs the suite that --suite names alone in both baselines and for each mutant" selectedSuite
            ]
        , testGroup
            "the journal"
            [ testCase "journals each run of a mutant as one record after its run and before the next run" journalsEachRun
            , testCase "reuses every record of an unchanged project, runs only the baselines, and keeps the run that the records name" resumedCampaign
            , testCase "names the inputs that changed, reuses no record, and removes the run that no record names anymore" changedInputs
            , testCase "names the suite whose executable changed and runs a mutant only in that suite" changedSuite
            , testCase "measures the requested mutant whatever the journal holds, journals its run, and lets a later campaign take that record" requestedMutant
            , testCase "takes every record in a campaign that selects the project's only package, since the selection is no input" selectedPackage
            , testCase "keeps the records of every suite across the selections of --suite" selectionsShareJournal
            , testCase "takes a torn last line as absent, skips a line it can't decode, and rewrites the journal with the records it keeps" damagedJournal
            , testCase "starts another journal after a line when the journal can't be read" unreadableJournal
            , testCase "ends a campaign whose journal can't be written with the status 5 and the journal's path" unwritableJournal
            , testCase "runs a mutant again whose record timed out under a shorter deadline than the campaign's" timedOutUnderLongerDeadline
            , testCase "runs a mutant again whose record took longer than the campaign's deadline" finishedUnderShorterDeadline
            , testCase "runs a mutant again whose record doesn't hold under the deadline of the campaign's timeout options" recordsUnderTimeoutOptions
            , testCase "names a suite whose executable can't be read, journals none of its runs, and keeps its records for a later campaign" unreadableSuiteExecutable
            , testCase "takes no record whose run's entry is a regular file or a symbolic link, and removes the entry at the end" runEntryOfOtherKind
            , testCase "keeps every record of earlier inputs at any stop of a campaign under other inputs until that campaign has journaled all its runs" stoppedUnderOtherInputs
            , testCase "digests each executable before it reads the next" digestsOneAtATime
            , testCase "names exactly the inputs that one change reaches, and reuses no record after it" eachInputAlone
            , testCase "ends a campaign whose journal fills up with the status 5, and the next campaign cuts off the incomplete line and takes the complete record" fullDisk
            ]
        , testGroup
            "interrupted campaigns"
            [ testCase "ends at each request that waits by the signal, with one line before the first mutant run and with the decided and the pending mutants after it, and changes nothing after the request" interruptedAtEachWait
            , testCase "leaves a mutant pending whose suites only partly ran, keeps the record of the run that ended, and runs only the rest in the next campaign" partlyRunMutant
            , testCase "reports the requested mutant as the one pending mutant to measure, in the singular" requestedMutantInterrupted
            , testCase "takes a status that the journal decides for a mutant after the interrupted run" journalAfterInterruption
            , testCase "reports a killed mutant, its duplicate, a pending mutant, and a not-reached one of an interrupted campaign with --group-duplicates, each streamed one with its line's status" groupedInterrupted
            , testCase "ends an interrupted campaign whose report can't be written with the status 5" unwritableInterruptedReport
            , testCase "says that the same command without --fresh continues an interrupted campaign with --fresh" freshInterrupted
            , testCase "counts a run that an interrupting signal ended as a kill, journals none of them, and runs that mutant again in the next campaign" signalledRuns
            ]
        , testGroup
            "progress"
            [ testCase "writes the phase lines before the baselines, each suite's line and the count after them, and each measured mutant's line after its run" measuredProgress
            , testCase "reports only the time since each parallel run started" parallelProgress
            , testCase "writes a mutant's line after its last run in two suites and before the next mutant's first run" twoSuiteProgress
            , testCase "writes only the line after cabal for a campaign that starts no suite" progressWithoutSuites
            , testCase "writes the phase lines before a baseline that fails" progressBeforeFailedBaseline
            , testCase "names a suite whose larger baseline passes the output cap right after its baseline line, and goes on" baselineBeyondCap
            , testCase "names a suite beyond the output cap once per campaign, before the interference check and beside the journal's line" floodingSuite
            ]
        , testGroup
            "ignore directives"
            [ testCase "skips the runs of an ignored mutant serially, in parallel, and after an interruption, with its joined reasons and the stale directive" ignoredCampaign
            , testCase "runs no suite when directives ignore every selected mutant, and gives a requested ignored mutant's reasons" onlyIgnored
            , testCase "measures a mutant whose units disagree on its directive and reports both directives as stale" disagreeingUnits
            , testCase "requires exactly 32 lowercase hexadecimal digits in source and dependency fingerprints" $ do
                let response :: String -> String -> Maybe InterfaceUsage
                    response source dependency = readInterfaceUsage (show (Just source, [("Layout.hs" :: FilePath, dependency)]))
                    short = replicate 31 'a'
                    valid = 'a' : short
                isJust (response valid valid) @?= True
                for_ [short, '0' : valid, 'A' : short, 'g' : short] $ \invalid -> do
                    response invalid valid @?= Nothing
                    response valid invalid @?= Nothing
            , testCase "measures a directive's mutant beside an interface without a manifest's evidence" unattestedDirective
            , testCase "groups no duplicate with an ignored representative" groupedIgnored
            , testCase "groups peers only when every interface disables rewriting or every import is local" groupingWithRules
            ]
        , testGroup
            "failures"
            [ testCase "ends each usage error with the status 64 without a request" usageErrors
            , testCase "ends a malformed or a repeated --timeout-factor with the status 64 and its line, without a request" timeoutFactorErrors
            , testCase "ends a malformed or a repeated --timeout-floor with the status 64 and a line that asks for an unsigned number, without a request" timeoutFloorErrors
            , testCase "ends each failure of the project's shape with the status 5 without a cabal request" projectShape
            , testCase "ends a failed build with 4, cabal that didn't start with 5, and a failure marker with 5 beside cabal's status 0" cabalFailures
            , testCase "ends a campaign without an explicit plugin under a toolchain that the bundled plugin doesn't serve with 4, naming both, before cabal starts" unservedToolchain
            , testCase "ends a missing capture, a capture of another campaign, and a stray name in the capture directory with the status 5" captureFailures
            , testCase "ends two captures that spell one file differently as duplicates, and a capture of no suite's file as one without a suite" spelledCaptureFailures
            , testCase "ends a missing, a stale, and an internal-error manifest with the status 5" manifestFailures
            , testCase "ends a failed baseline with 3 and its output files, and a foreign traced name with 5" runFailures
            , testCase "ends a completed campaign whose report can't be written with the status 5" unwritableReport
            , testCase "writes to every report target after a failed write and names the first target that failed" everyReportTarget
            , testCase "ends a completed campaign whose report path names a directory with the status 5, and leaves the directory" reportOntoDirectory
            , testCase "asks for a report destination before the salt's random bytes, and the world refuses one in a missing directory" missingReportDirectory
            , testCase "makes the build directory for a report destination directly in it, and writes the report there" reportIntoBuildDirectory
            , testCase "makes no build directory where both formats name one file outside it, beside a destination directly in it" conflictOutsideBuildDirectory
            , testCase "ends with the usage error where a link directly in the build directory and a spelling through .. name one file" conflictAcrossBuildDirectory
            , testCase "ends a plan that doesn't decode, a session that the protocol refuses, and an environment without variables with the status 5" protocolFailures
            , testCase "refuses a root and a mutable file whose canonical paths aren't valid Unicode, naming each path" pathsNotUnicode
            , testCase "refuses a root and a mutable file whose canonical paths aren't absolute, naming each path" pathsNotAbsolute
            , testCase "asks for 16 random bytes and refuses an answer of fewer or more bytes with that count" randomBytes
            ]
        , testGroup
            "the project root"
            [ testCase "takes a symbolic link to a package description as the description, and never a directory named like one" rootEntries
            , testCase "ends a campaign whose run directory already exists with the status 5 before cabal starts" existingRunDirectory
            , testCase "names a mutable source, a capture, a failure marker, and the plan that can't be read, a linked source by its canonical path, and never a missing manifest" unreadableFiles
            , testCase "counts a manifest that can't be read as one that doesn't decode, which the missing manifests name" unreadableManifest
            , testCase "never follows a symbolic link below the build directory to a manifest" linkedManifest
            , testCase "ends a baseline and a mutant's run that didn't start with the status 5, naming the suite and its executable" suitesThatDidNotStart
            , testCase "takes a missing working directory and an output file that can't be created as a suite that didn't start" failuresBeforeTheProcess
            , testCase "ends a campaign whose .gitignore or session file can't be written with the status 5 before cabal starts" unwritableWorkspace
            , testCase "runs cabal twice after the dry run for a package with an internal library, both times with the same wrapper flag, and completes the campaign" (internalLibraryRuns [])
            , testCase "consults the plan when a library under test shares its package with an executable" mixedPackagePlan
            , testCase "builds before capture when only one of two packages has an internal library" (internalLibraryRuns ["support"])
            ]
        ]

-- | A whole-line directive on this line with this reason and these matched mutants.
directiveAt :: Int -> Text -> [MutantId] -> IO IgnoreDirective
directiveAt line reason ids = either (assertFailure . show) (\site -> pure (IgnoreDirective site reason (Set.fromList ids))) (sourceSpan line 1 line 40)

-- | The world whose manifest at this path below the build directory records these directives.
withDirectives :: FilePath -> [IgnoreDirective] -> World -> IO World
withDirectives path directives world = case lookup path (cabalOutputs (worldCabal world)) of
    Just (RegularFile bytes) | Right manifest <- decodeManifest bytes -> pure (withOutput path (Just (RegularFile (encodeManifest manifest{manifestOutcome = withIgnoreDirectives directives (manifestOutcome manifest)}))) world)
    _ -> assertFailure ("expected a manifest at " <> path)

layoutManifestPath :: FilePath
layoutManifestPath = "build/layout-0/build/Layout.infector.json"

{- | The default project whose survived mutant three directives ignore with two distinct reasons, and with a stale directive on the first line.
The stale directive's reason holds a line feed.
-}
ignoringWorld :: Fixture -> IO (World, IgnoreDirective, Text)
ignoringWorld values = do
    (_, survived, _, _) <- mutantIds values
    stale <- directiveAt 1 "Nothing\nhere." []
    matching <- sequence [directiveAt 2 "Either order." [survived], directiveAt 4 "Ties never occur." [survived], directiveAt 6 "Either order." [survived]]
    world <- withDirectives layoutManifestPath (stale : matching) (layoutWorld values)
    pure (world, stale, "Either order. | Ties never occur.")

-- | The report of the default project with these annotations, baseline, failure, statuses, and runs.
annotatedReport :: Fixture -> ReportAnnotations -> BaselineStatus -> Maybe ExitStatus -> [MutantStatus] -> [[(Text, MutantStatus)]] -> Entry
annotatedReport values annotations baseline failure statuses = RegularFile . reportWithAnnotations values annotations baseline failure statuses [(suiteId, suiteExecutable)]

{- | Directives exclude the mutant that would survive.
The suite skips the mutant, and the report lists its reasons and the stale directive.
The parallel campaign agrees, and an interruption keeps the ignored status.
-}
ignoredCampaign :: Assertion
ignoredCampaign = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    (world, stale, reason) <- ignoringWorld values
    (outcome, after) <- campaign world arguments
    let statuses = [Killed, Ignored, NotReached, NotActivated]
        annotations = ReportAnnotations Map.empty (Map.singleton survived reason) (Map.singleton (fixtureLayout values) [stale])
    (summaryLine outcome, snd (outcomeExit outcome)) @?= (["infector: 1 killed, 1 not-reached, 1 not-activated, 1 ignored"], UndetectedMutants)
    reportOf after @?= Just (annotatedReport values annotations BaselinePassed Nothing statuses [[(suiteId, Killed)], [], [], [(suiteId, NotActivated)]])
    sort (mutantRuns after) @?= sort [(suiteId, digits killed), (suiteId, digits notActivated)]
    take 3 (progressLog after) @?= ["cabal", "infector: checking the build's mutants", "infector: stale ignore directive at src/Layout.hs:1:1: Nothing<U+000A>here."]
    filter (Text.isInfixOf "selected") (progressLog after) @?= ["infector: 4 mutants selected: 2 to measure, 1 not-reached, 1 ignored"]
    -- Selecting another mutant leaves the matched directives out of the stale ones.
    (chosen, narrowed) <- campaign world (arguments <> ["--mutant", digits killed])
    (summaryLine chosen, filter (\line -> any (`Text.isInfixOf` line) ["stale", "selected"]) (progressLog narrowed))
        @?= (["infector: 1 killed"], ["infector: stale ignore directive at src/Layout.hs:1:1: Nothing<U+000A>here.", "infector: 1 mutant selected: 1 to measure"])
    (parallel, concurrent) <- campaign world (arguments <> ["--jobs=2"])
    (parallel, reportOf concurrent, sort (mutantRuns concurrent)) @?= (outcome, reportOf after, sort (mutantRuns after))
    for_ [arguments, arguments <> ["--jobs=2"], arguments <> ["--min-score=0"]] $ \options -> do
        (_, whole) <- campaign world options
        (interruption, halted) <- campaign (interruptedBefore Interrupt (waitsBeforeMutantRuns whole) world) options
        case interruption of
            CampaignInterrupted Interrupt (DuringMutantRuns ReuseJournal summary 2) -> (summaryCount Ignored summary, summaryCount Pending summary) @?= (1, 2)
            _ -> assertFailure (show interruption)
        reportOf halted @?= Just (annotatedReport values annotations BaselinePassed (Just (Interrupted Interrupt)) [Pending, Ignored, NotReached, Pending] [[], [], [], []])

{- | Directives that cover every mutant leave nothing to measure, so the campaign runs no suite.
The terminal gives the reasons for a requested exclusion and checks for stale directives across the build.
-}
onlyIgnored :: Assertion
onlyIgnored = do
    values <- either assertFailure pure fixture
    binding <- directiveAt 2 "The order of ties can vary." (fixtureIds values)
    world <- withDirectives layoutManifestPath [binding] (layoutWorld values)
    (outcome, after) <- campaign world arguments
    outcomeExit outcome @?= (["infector: 4 ignored"], GatePassed)
    (progressLog after, [() | RanSuite{} <- worldLog after]) @?= (["cabal", "infector: checking the build's mutants"], [])
    reportOf after @?= Just (annotatedReport values (ReportAnnotations Map.empty (Map.fromList [(mutant, "The order of ties can vary.") | mutant <- fixtureIds values]) Map.empty) BaselineNotRun Nothing (replicate 4 Ignored) (replicate 4 []))
    (_, survived, _, _) <- mutantIds values
    (ignoring, _, reason) <- ignoringWorld values
    (single, requested) <- campaign ignoring (arguments <> ["--mutant", digits survived])
    (snd (outcomeExit single), filter (Text.isPrefixOf "Test execution") (fst (outcomeExit single)), summaryLine single) @?= (GatePassed, ["Test execution skipped by ignore directive: " <> reason], ["infector: 1 ignored"])
    (filter (Text.isInfixOf "stale") (progressLog requested), [() | RanSuite{} <- worldLog requested]) @?= (["infector: stale ignore directive at src/Layout.hs:1:1: Nothing<U+000A>here."], [])

{- | A second unit compiles @src/Layout.hs@ with another reason for the survived mutant's directive, so neither directive ignores it and both are stale.
The same directive in both units ignores it.
-}
disagreeingUnits :: Assertion
disagreeingUnits = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    ties <- directiveAt 4 "Ties never occur." [survived]
    order <- directiveAt 4 "Either order." [survived]
    let copied directive = withOutput "build/layout-0/build/copy/Layout.infector.json" (Just (RegularFile (encodeManifest (manifestOf values (fixtureLayout values) "Layout" layoutSource (map fst (fixtureRecords values))){manifestUnit = "copy", manifestOutcome = withIgnoreDirectives [directive] (Instrumented (Instrumentation (map fst (fixtureRecords values)) [] []))})))
    disagreeing <- copied order <$> withDirectives layoutManifestPath [ties] (layoutWorld values)
    (_, after) <- campaign disagreeing arguments
    reportOf after @?= Just (annotatedReport values (ReportAnnotations Map.empty Map.empty (Map.singleton (fixtureLayout values) [order, ties])) BaselinePassed Nothing (map snd (fixtureRecords values)) [[(suiteId, Killed)], [(suiteId, Survived)], [], [(suiteId, NotActivated)]])
    filter (Text.isInfixOf "stale") (progressLog after) @?= ["infector: stale ignore directive at src/Layout.hs:4:1: " <> reason | reason <- ["Either order.", "Ties never occur."]]
    agreeing <- copied ties <$> withDirectives layoutManifestPath [ties] (layoutWorld values)
    (_, agreed) <- campaign agreeing arguments
    [() | (_, active) <- mutantRuns agreed, active == digits survived] @?= []

-- | An interface without the evidence of a manifest leaves every directive's mutant measured, without making the directive stale.
unattestedDirective :: Assertion
unattestedDirective = do
    values <- either assertFailure pure fixture
    (world, stale, _) <- ignoringWorld values
    let withInterface bytes = withOutput "build/layout-0/build/copy/Layout.hi" (Just (RegularFile bytes)) world
        unattested bytes = interfaceResponse (Just bytes) []
    (outcome, after) <- campaign (withInterface "") arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    reportOf after @?= Just (annotatedReport values (ReportAnnotations Map.empty Map.empty (Map.singleton (fixtureLayout values) [stale])) BaselinePassed Nothing (map snd (fixtureRecords values)) [[(suiteId, Killed)], [(suiteId, Survived)], [], [(suiteId, NotActivated)]])
    filter (Text.isInfixOf "stale") (progressLog after) @?= ["infector: stale ignore directive at src/Layout.hs:1:1: Nothing<U+000A>here."]
    filter (Text.isInfixOf "selected") (progressLog after) @?= ["infector: 4 mutants selected: 3 to measure, 1 not-reached"]
    (_, sameSource) <- campaign (withInterface (unattested layoutSource)) arguments
    reportOf sameSource @?= reportOf after
    (_, original) <- campaign world arguments
    (_, otherFile) <- campaign (withInterface (unattested otherSource)) arguments
    reportOf otherFile @?= reportOf original
    assertBool "an unknown source or a copy of Layout prevents the exclusion" (reportOf otherFile /= reportOf after)

-- | An unrelated interface can exclude a rule proof even when its source has no mutants.
groupingWithRules :: Assertion
groupingWithRules = do
    values <- either assertFailure pure fixture
    (first, second, third) <- case sort (fixtureIds values) of
        [a, b, c, _] -> pure (a, b, c)
        _ -> assertFailure "expected four mutants"
    let active = [first, second, third]
        acts = (Nothing, SuiteAct (map digits active) (Just (ExitedWith 0))) : [(Just (digits mutant), SuiteAct [digits mutant] (Just (ExitedWith 1))) | mutant <- active]
        world = groupedWorld values (projectWorld values [("layout-test", suiteExecutable, acts)])
        attach file source rules =
            let path = "build/layout-0/build/" <> file
                witness = path <> ".infector-rules"
                scope = encodeRuleScope bundledPluginBuild (fixtureDigest values) rules
                interface = interfaceResponse (Just source) [(root </> "dist-infector" </> witness, scope)]
             in withOutput path (Just (RegularFile interface)) . withOutput witness (Just (RegularFile scope))
        check left right expected = do
            let project = attach "Layout.hi" layoutSource left (attach "Other.hi" otherSource right world)
            (_, after) <- campaign project (arguments <> ["--group-duplicates"])
            mutantRuns after @?= [(suiteId, digits mutant) | mutant <- expected]
        disabled = RuleScope True Nothing
        local = RuleScope False (Just ["layout-0-inplace"])
        grouped = [first, third]
    check disabled disabled grouped
    check disabled (RuleScope False Nothing) active
    check local (RuleScope False (Just [])) grouped
    check local (RuleScope False Nothing) active
    check local (RuleScope False (Just ["layout-0-inplace", "external"])) active

-- | An ignored representative stands for no duplicate, so its peer runs itself.
groupedIgnored :: Assertion
groupedIgnored = do
    values <- either assertFailure pure fixture
    (first, second, third) <- case sort (fixtureIds values) of
        [a, b, c, _] -> pure (a, b, c)
        _ -> assertFailure "expected four mutants"
    ignored <- directiveAt 1 "Either order." [first]
    let acts = (Nothing, SuiteAct (map digits [first, second, third]) (Just (ExitedWith 0))) : [(Just (digits mutant), SuiteAct [digits mutant] (Just (ExitedWith 1))) | mutant <- [first, second, third]]
    world <- withDirectives "build/layout-0/build/Layout.hi.infector.json" [ignored] (groupedWorld values (projectWorld values [("layout-test", suiteExecutable, acts)]))
    (outcome, after) <- campaign world (arguments <> ["--group-duplicates"])
    (snd (outcomeExit outcome), summaryLine outcome, mutantRuns after) @?= (UndetectedMutants, ["infector: 2 killed, 1 not-reached, 1 ignored"], [(suiteId, digits second), (suiteId, digits third)])
    case reportOf after of
        Just (RegularFile bytes) -> ("duplicate-of" `ByteString.isInfixOf` bytes, "\"ignore-reason\": \"Either order.\"" `ByteString.isInfixOf` bytes) @?= (False, True)
        _ -> assertFailure "expected the report"

-- | The outcome of the program in the world, which fails the test when the world refuses a request.
campaign :: World -> [String] -> IO (RunOutcome, World)
campaign world campaignArguments = either assertFailure pure (interpret world (runCampaign ':' campaignArguments))

-- | The outcome of a campaign that stops with this failure.
stopped :: CampaignFailure -> RunOutcome
stopped = CampaignStopped

withCabal :: (WorldCabal -> WorldCabal) -> World -> World
withCabal change world = world{worldCabal = change (worldCabal world)}

-- | The world with this entry at this path, or without the path.
withEntry :: FilePath -> Maybe Entry -> World -> World
withEntry path entry world = world{worldEntries = Map.alter (const entry) path (worldEntries world)}

-- | The world whose cabal leaves this entry below the build directory, or nothing there.
withOutput :: FilePath -> Maybe Entry -> World -> World
withOutput path entry = withCabal (\cabal -> cabal{cabalOutputs = [(other, kept) | (other, kept) <- cabalOutputs cabal, other /= path] <> [(path, new) | Just new <- [entry]]})

withActs :: FilePath -> [(Maybe String, SuiteAct)] -> World -> World
withActs executable acts world = world{worldSuites = Map.insert executable acts (worldSuites world)}

ranCabal :: World -> Bool
ranCabal world = not (null [() | RanCabal{} <- worldLog world])

-- | Whether the log holds no request that changes the file system or starts a process, so the project stays without @dist-infector@.
changedNothing :: World -> Bool
changedNothing world = null [() | event <- worldLog world, changes event]
  where
    changes :: Event -> Bool
    changes event = case event of
        MadeDirectories _ -> True
        MadeNewDirectory _ _ -> True
        RemovedRuns _ _ -> True
        Wrote{} -> True
        Appended{} -> True
        RanCabal{} -> True
        RanSuite{} -> True
        _ -> False

digits :: MutantId -> String
digits = Text.unpack . renderMutantId

-- | The four mutant ids of the fixture: killed, survived, not reached, and not activated.
mutantIds :: Fixture -> IO (MutantId, MutantId, MutantId, MutantId)
mutantIds values = case fixtureIds values of
    [killed, survived, notReached, notActivated] -> pure (killed, survived, notReached, notActivated)
    _ -> assertFailure "expected four mutants"

cabalBeforeSession :: Assertion
cabalBeforeSession = do
    values <- either assertFailure pure fixture
    let program :: Program ()
        program = void $ request (RunCabal (cabalTestArguments (CabalTestRequest (root </> "dist-infector") "/work/db" (UnitId "x") (sessionFile values) "/work/bin/infector" [])) Map.empty root id)
    assertRefused "the session file doesn't exist" (interpret (layoutWorld values) program)

-- | The two output files beside this trace directory.
outputsBeside :: FilePath -> SuiteOutputPaths
outputsBeside trace = SuiteOutputPaths{suiteStandardOutput = trace <> ".stdout", suiteStandardError = trace <> ".stderr"}

-- | Runs a suite whose two output files sit beside this trace directory.
suiteBeside :: FilePath -> SuiteRun -> Program ()
suiteBeside trace run = void $ request (RunSuite run (outputsBeside trace) id)

-- | The output files of the first run hold the cap's bytes together, and those of the second hold one byte more.
cappedRuns :: Assertion
cappedRuns = do
    values <- either assertFailure pure fixture
    let half = outputLimitBytes `div` 2
        within = runDirectoryOf values </> "within"
        beyond = runDirectoryOf values </> "beyond"
        world = (layoutWorld values){worldOutputBytes = Map.fromList [(within <> ".stdout", half), (within <> ".stderr", half), (beyond <> ".stdout", half), (beyond <> ".stderr", half + 1)]}
        runIn :: FilePath -> Program (Waited (Maybe DeadlineRunEnding))
        runIn trace = do
            request (MakeDirectories [trace] ())
            request (RunWithDeadline 5000000 (SuiteRun suiteExecutable suiteArguments root (Map.singleton "INFECTOR_TRACE" trace) trace) (outputsBeside trace) id)
    (endings, _) <- either assertFailure pure (interpret world (traverse runIn [within, beyond]))
    endings @?= [Answered (Just (RunEndedAs Passed)), Answered (Just (RunEndedAs ExceededOutputLimit))]

reusedTraceDirectory :: Assertion
reusedTraceDirectory = do
    values <- either assertFailure pure fixture
    (killed, _, _, notActivated) <- mutantIds values
    let trace = runDirectoryOf values </> "trace"
        runOf mutant = SuiteRun suiteExecutable suiteArguments root (Map.fromList [("INFECTOR_TRACE", trace), ("INFECTOR_ACTIVE", digits mutant)]) trace
        -- Two runs in one trace directory, the first of this mutant.
        twice :: MutantId -> Program ()
        twice mutant = do
            request (MakeDirectories [trace] ())
            suiteBeside trace (runOf mutant)
            suiteBeside trace (runOf killed)
        stray :: Program ()
        stray = do
            request (MakeDirectories [trace] ())
            suiteBeside trace (runOf killed)
    -- The run of the not-activated mutant leaves its trace directory empty, and the world still refuses the second run there.
    mapM_ (assertRefused "an earlier suite run used" . interpret (layoutWorld values) . twice) [killed, notActivated]
    assertRefused "isn't empty when its suite starts" (interpret (withEntry (trace </> "stray") (Just (RegularFile "")) (layoutWorld values)) stray)

-- | A removal that names a run without an entry succeeds and changes no entry, and a removal from a runs directory that doesn't exist is a refusal.
removalWithoutEntry :: Assertion
removalWithoutEntry = do
    values <- either assertFailure pure fixture
    let runs = runsDirectory root
        removal :: Program ()
        removal = request (RemoveRuns runs [fixtureRun values] ())
        world = layoutWorld values
        withRuns = foldr (\path -> withEntry path (Just Directory)) world [root </> "dist-infector", root </> "dist-infector/infector", runs]
    after <- either assertFailure (pure . snd) (interpret withRuns removal)
    worldEntries after @?= worldEntries withRuns
    assertRefused "remove runs from" (interpret world removal)

{- | A walk of a link to a directory with four entries below it.
They're a file, a file in a subdirectory, a link to a file, and a link to another directory with a file.
The walk gives the two files through the link's path and nothing through the links below it.
-}
linkedWalk :: Assertion
linkedWalk = do
    values <- either assertFailure pure fixture
    let entries :: [(FilePath, Entry)]
        entries =
            [ ("/work/real", Directory)
            , ("/work/real/a.json", RegularFile "a")
            , ("/work/real/sub", Directory)
            , ("/work/real/sub/b.json", RegularFile "b")
            , ("/work/real/sub/linked.json", SymbolicLink "/work/real/a.json")
            , ("/work/real/elsewhere", SymbolicLink "/work/other")
            , ("/work/other", Directory)
            , ("/work/other/c.json", RegularFile "c")
            , ("/work/link", SymbolicLink "/work/real")
            ]
        world = foldr (\(path, entry) -> withEntry path (Just entry)) (layoutWorld values) entries
    walked <- either assertFailure (pure . fst) (interpret world (request (RegularFilesBelow "/work/link" id)))
    sort walked @?= ["/work/link/a.json", "/work/link/sub/b.json"]

-- | Two appends to a missing file, one to a directory, and one to an unwritable path, and then one below a missing directory.
worldAppends :: Assertion
worldAppends = do
    values <- either assertFailure pure fixture
    let journal = root </> "journal.jsonl"
        appends :: [(FilePath, ByteString.ByteString)]
        appends = [(journal, "first\n"), (journal, "second\n"), (root </> "src", "third\n"), ("/work/unwritable", "fourth\n")]
        world = (layoutWorld values){worldUnwritable = Set.singleton "/work/unwritable"}
    (answers, after) <- either assertFailure pure (interpret world (traverse (\(path, bytes) -> request (AppendDurably path bytes id)) appends))
    (answers, [Map.lookup path (worldEntries after) | path <- [journal, root </> "src", "/work/unwritable"]])
        @?= ([True, True, False, False], [Just (RegularFile "first\nsecond\n"), Just Directory, Nothing])
    reverse (worldLog after) @?= zipWith (\(path, bytes) answered -> Appended path bytes answered) appends answers
    assertRefused "append to" (interpret world (void (request (AppendDurably (root </> "missing" </> "journal.jsonl") "first\n" id))))

-- | A program of three appends, stopped after none, two, and three of them, and one of four that finishes.
worldStop :: Assertion
worldStop = do
    values <- either assertFailure pure fixture
    let journal = root </> "journal.jsonl"
        program :: Program [Bool]
        program = traverse (\bytes -> request (AppendDurably journal bytes id)) ["first\n", "second\n", "third\n"]
        stopped' count = either assertFailure pure (interruptAfter count (layoutWorld values) program)
        bytesAt world = Map.lookup journal (worldEntries world)
    (none, afterNone) <- stopped' 0
    (two, afterTwo) <- stopped' 2
    (three, afterThree) <- stopped' 3
    (four, afterFour) <- stopped' 4
    [(fmap length none, bytesAt afterNone), (fmap length two, bytesAt afterTwo), (fmap length three, bytesAt afterThree), (fmap length four, bytesAt afterFour)]
        @?= [(Nothing, Nothing), (Nothing, Just (RegularFile "first\nsecond\n")), (Just 3, Just (RegularFile "first\nsecond\nthird\n")), (Just 3, Just (RegularFile "first\nsecond\nthird\n"))]

unknownRead :: Assertion
unknownRead = do
    values <- either assertFailure pure fixture
    assertRefused "which no scenario put there" (interpret (layoutWorld values) (void $ request (ReadFileBytes (root </> "missing.hs") id)))

mismatchedRun :: Assertion
mismatchedRun = do
    values <- either assertFailure pure fixture
    let trace = runDirectoryOf values </> "trace"
        runWith arguments' directory = SuiteRun suiteExecutable arguments' directory (Map.fromList [("INFECTOR_TRACE", trace)]) trace
        programOf :: SuiteRun -> Program ()
        programOf suiteRun = do
            request (MakeDirectories [trace] ())
            suiteBeside trace suiteRun
    mapM_ (assertRefused "other arguments or another working directory" . interpret (layoutWorld values) . programOf) [runWith (suiteArguments <> ["--extra"]) root, runWith suiteArguments "/work"]

mismatchedTrace :: Assertion
mismatchedTrace = do
    values <- either assertFailure pure fixture
    let trace = runDirectoryOf values </> "trace"
        suiteRun = SuiteRun suiteExecutable suiteArguments root (Map.fromList [("INFECTOR_TRACE", trace)]) (trace <> "-other")
        program :: Program ()
        program = do
            request (MakeDirectories [trace, trace <> "-other"] ())
            suiteBeside trace suiteRun
    assertRefused "differs from its INFECTOR_TRACE" (interpret (layoutWorld values) program)

missingListing :: Assertion
missingListing = do
    values <- either assertFailure pure fixture
    mapM_ (\path -> assertRefused "list the entries of" (interpret (layoutWorld values) (void $ request (DirectoryEntries path id)))) [root </> "dist-infector/infector/runs", root </> "README.md"]

assertRefused :: String -> Either String a -> Assertion
assertRefused expected result = case result of
    Left message -> assertBool ("expected a refusal that says " <> show expected <> ", but got " <> show message) (expected `isInfixOf` message)
    Right _ -> assertFailure ("expected the world to refuse the program with " <> show expected)

-- | The default project, whose four mutants each end with another status.
mixedCampaign :: Assertion
mixedCampaign = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReport values))
    [cabalArguments | RanCabal cabalArguments _ _ <- reverse (worldLog world)]
        @?= [snd (cabalTestCommands (Just "/toolchain/libHSinfector-plugin.so") (CabalTestRequest (root </> "dist-infector") "/work/db" (UnitId "infector-plugin-0-inplace") (sessionFile values) "/work/bin/infector" ["--project-dir=."]))]
    [Map.lookup path (worldEntries world) | path <- [root </> "dist-infector/.gitignore", sessionFile values]]
        @?= [Just (RegularFile gitignoreContent), Just (RegularFile (fixtureSession values))]
    length [() | RanSuite{} <- worldLog world] @?= 5
    -- The first run in a project without a workspace has no earlier run, so it asks for no removal at all.
    [() | RemovedRuns{} <- worldLog world] @?= []

-- | A large limit needs no more workers than runnable mutants.
parallelCampaigns :: Assertion
parallelCampaigns = do
    values <- either assertFailure pure fixture
    let world = layoutWorld values
        runs after = length [() | RanSuite{} <- worldLog after]
        checks = filter (Text.isInfixOf "for interference") . progressLog
    (original, serial) <- campaign world arguments
    (one, single) <- campaign world (arguments <> ["--jobs=1"])
    (one, worldLog single) @?= (original, worldLog serial)
    for_ [(2, 2), (maxBound :: Int, 3)] $ \(limit, probes) -> do
        (outcome, parallel) <- campaign world (arguments <> ["--jobs", show limit])
        (outcome, reportOf parallel, sort (mutantRuns parallel)) @?= (original, reportOf serial, sort (mutantRuns serial))
        (runs parallel, length (journalRecords parallel)) @?= (runs serial + probes, 3)
        checks parallel @?= ["infector: checking 1 suite for interference with up to " <> Text.pack (show probes) <> " runs at once"]
        (again, reused) <- campaign (nextCampaign 17 parallel) (arguments <> ["--jobs=4"])
        (again, runs reused, journalOf reused) @?= (original, 2, journalOf parallel)
        checks reused @?= []
    (two, paired) <- campaign (twoSuiteScenario values) arguments
    (together, overlapping) <- campaign (twoSuiteScenario values) (arguments <> ["--jobs=2"])
    (together, reportOf overlapping, sort (mutantRuns overlapping)) @?= (two, reportOf paired, sort (mutantRuns paired))

{- | The first mutant has a record without a witness, so it can't stand for the second.
Only the second still needs a run of its suite, which can overlap the other suite's two runs.
-}
parallelDependent :: Assertion
parallelDependent = do
    values <- either assertFailure pure fixture
    (first, second, third, fourth) <- case sort (fixtureIds values) of
        [a, b, c, d] -> pure (a, b, c, d)
        _ -> assertFailure "expected four mutants"
    let passing markers = SuiteAct (map digits markers) (Just (ExitedWith 0))
        world =
            groupedWorld values $
                twoSuiteWorld
                    values
                    [(Nothing, passing [first, second]), (Just (digits first), passing []), (Just (digits second), passing [second])]
                    [(Nothing, passing [third, fourth]), (Just (digits third), passing [third]), (Just (digits fourth), passing [fourth])]
        grouped = arguments <> ["--group-duplicates"]
    (_, recorded) <- campaign world (grouped <> ["--mutant", digits first])
    (_, resumed) <- campaign (nextCampaign 17 recorded) (grouped <> ["--jobs=3"])
    sort (mutantRuns resumed) @?= [(doctestsId, digits second), (suiteId, digits third), (suiteId, digits fourth)]
    let baselines = [suiteOf (viewExecutable view) | RanSuite view _ _ <- worldLog resumed, Nothing <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]]
    sort baselines @?= replicate 3 doctestsId <> replicate 4 suiteId

{- | The first mutant exceeds its deadline under load and again in isolation.
Only the confirmation may supply a record.
When the campaign stops after the first result, a serial retry under lighter load can decide the mutant differently.
-}
parallelTimeout :: Assertion
parallelTimeout = do
    values <- either assertFailure pure fixture
    let world = layoutWorld values
        parallel = arguments <> ["--jobs=3"]
    (_, usual) <- campaign world arguments
    first <- case mutantRuns usual of
        (_, active) : _ -> pure active
        [] -> assertFailure "expected a run to delay"
    let slow = world{worldDurations = Map.singleton first 7000000000}
        numbers after = [recordNumber record | record <- journalRecords after, digits (recordMutant record) == first]
    (_, serial) <- campaign slow arguments
    (_, confirmed) <- campaign slow parallel
    reportOf confirmed @?= reportOf serial
    sort (mutantRuns confirmed) @?= sort ((suiteId, first) : mutantRuns serial)
    numbers confirmed @?= [2]
    (_, reused) <- campaign (nextCampaign 17 confirmed) arguments
    (mutantRuns reused, reportOf reused) @?= ([], reportOf serial)
    let cut = interruptedBefore Interrupt (waitsBeforeMutantRuns confirmed + 1) slow
    (interruption, halted) <- campaign cut parallel
    snd (outcomeExit interruption) @?= Interrupted Interrupt
    (mutantRuns halted, numbers halted) @?= ([(suiteId, first)], [])
    (_, resumed) <- campaign (nextCampaign 17 halted){worldDurations = Map.empty} arguments
    (mutantRuns resumed, reportOf resumed) @?= (mutantRuns usual, reportOf usual)

{- | A 5.5-second run exceeds the first suite's 5-second deadline and meets the second suite's 6-second deadline.
The second suite detects the mutant.
The journal keeps both observations for a serial retry.
-}
timeoutBeforeKill :: Assertion
timeoutBeforeKill = do
    values <- either assertFailure pure fixture
    (killed, _, _, _) <- mutantIds values
    let readings :: [Integer]
        readings = map (* 1000000000) [10, 11, 20, 22, 30, 31, 40, 41]
        world = (twoSuiteScenario values){worldClock = readings, worldDurations = Map.singleton (digits killed) 5500000000}
        recorded after = [(recordSuite record, recordObservation record) | record <- journalRecords after, recordMutant record == killed]
    (_, serial) <- campaign world arguments
    (_, confirmed) <- campaign world (arguments <> ["--jobs=2"])
    (_, retried) <- campaign (nextCampaign 17 confirmed){worldClock = readings} arguments
    mutantRuns retried @?= []
    [suite | (suite, active) <- mutantRuns confirmed, active == digits killed] @?= [doctestsId, doctestsId, suiteId]
    map fst (recorded confirmed) @?= [doctestsId, suiteId]
    recorded confirmed @?= recorded serial
    reportOf confirmed @?= reportOf serial
    reportOf retried @?= reportOf confirmed
    journalOf retried @?= journalOf confirmed

baselineDeadlines :: Assertion
baselineDeadlines = do
    values <- either assertFailure pure fixture
    let check readings = do
            (_, result) <- campaign (layoutWorld values){worldClock = map (* 1000000000) readings} arguments
            (worldClock result, worldDeadlines result) @?= ([], replicate 3 12000000)
    mapM_ check [[40, 44, 80, 82], [40, 42, 80, 84]]

{- | A longer baseline of four seconds under each choice of the two timeout options.
Without an option the deadline is three times the baseline, as before the options existed.
With them it's the larger of the floor and the factor times the baseline, rounded up to a whole microsecond.
Each case gives the options, the deadline of the @baseline@ line, and the microseconds that bound each of the three runs.
-}
optionDeadlines :: Assertion
optionDeadlines = do
    values <- either assertFailure pure fixture
    let bounded :: [String] -> IO ([Text], [Int])
        bounded options = do
            (_, result) <- campaign (longBaselines (layoutWorld values)) (arguments <> options)
            pure ([line | line <- progressLog result, "infector: baseline" `Text.isPrefixOf` line], worldDeadlines result)
        cases :: [([String], Text, Int)]
        cases =
            [ ([], "12.0 s", 12000000)
            , (["--timeout-factor", "3", "--timeout-floor", "5"], "12.0 s", 12000000)
            , (["--timeout-factor", "1.5", "--timeout-floor", "2"], "6.0 s", 6000000)
            , (["--timeout-factor", "1.5", "--timeout-floor", "7.5"], "7.5 s", 7500000)
            , (["--timeout-floor=7.500000", "--timeout-factor=001.50"], "7.5 s", 7500000)
            , (["--timeout-factor", "1", "--timeout-floor", "0"], "4.0 s", 4000000)
            , (["--timeout-factor", "1.0000001", "--timeout-floor", "0.000001"], "4.0 s", 4000001)
            , (["--timeout-factor", "3", "--timeout-floor", "12.000001"], "12.0 s", 12000001)
            , (["--timeout-factor", "2.5"], "10.0 s", 10000000)
            , (["--timeout-factor", "1"], "5.0 s", 5000000)
            , (["--timeout-floor", "20"], "20.0 s", 20000000)
            ]
    results <- traverse (\(options, _, _) -> (,) options <$> bounded options) cases
    results @?= [(options, (["infector: baseline layout:test:layout-test 4.0 s, deadline " <> shown], replicate 3 microseconds)) | (options, shown, microseconds) <- cases]

{- | The replay command of the survived mutant under each choice of the two timeout options.
A replay under other deadlines could give another status than the campaign did, so the command repeats each option that the campaign named.
It keeps the option's spelling, puts the factor before the floor, and leaves out an option that the campaign didn't name.
-}
replayedTimeouts :: Assertion
replayedTimeouts = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let replayed :: [String] -> IO [Text]
        replayed options = do
            (outcome, _) <- campaign (layoutWorld values) (arguments <> options <> ["--mutant", digits survived])
            pure (filter ("infector run " `Text.isPrefixOf`) (fst (outcomeExit outcome)))
        cases :: [([String], Text)]
        cases =
            [ ([], "")
            , (["--timeout-floor=07.500", "--timeout-factor", "001.50"], " --timeout-factor 001.50 --timeout-floor 07.500")
            , (["--timeout-factor", "3"], " --timeout-factor 3")
            , (["--timeout-floor", "5"], " --timeout-floor 5")
            ]
    commands <- traverse (replayed . fst) cases
    commands @?= [["infector run --mutant " <> renderMutantId survived <> " --plugin-package-db /work/db --plugin-unit-id infector-plugin-0-inplace" <> named] | (_, named) <- cases]

{- | The replay command of the survived mutant in a campaign of one named suite and in one of both.
The other suite could detect a mutant that the campaign reports, so the command repeats the campaign's suites in ascending order.
-}
replayedSuites :: Assertion
replayedSuites = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let replayed :: [String] -> IO [Text]
        replayed options = do
            (outcome, _) <- campaign (twoSuiteScenario values) (["run", "--mutate-package=layout"] <> drop 1 arguments <> options <> ["--mutant", digits survived])
            pure (filter ("infector run " `Text.isPrefixOf`) (fst (outcomeExit outcome)))
        cases :: [([String], Text)]
        cases =
            [ (["--suite", Text.unpack suiteId], "--suite 'layout:test:layout-test' ")
            , (["--suite", Text.unpack suiteId, "--suite", Text.unpack doctestsId], "--suite 'layout:test:layout-doctests' --suite 'layout:test:layout-test' ")
            ]
    commands <- traverse (replayed . fst) cases
    commands @?= [["infector run --mutate-package layout " <> named <> "--mutant " <> renderMutantId survived <> " --plugin-package-db /work/db --plugin-unit-id infector-plugin-0-inplace"] | (_, named) <- cases]

allKilled :: Assertion
allKilled = do
    values <- either assertFailure pure fixture
    let names = map digits (fixtureIds values)
    (outcome, _) <- campaign (withActs suiteExecutable ((Nothing, SuiteAct names (Just (ExitedWith 0))) : [(Just name, SuiteAct [name] (Just (ExitedWith 1))) | name <- names]) (layoutWorld values)) arguments
    snd (outcomeExit outcome) @?= GatePassed

onlyInconclusive :: Assertion
onlyInconclusive = do
    values <- either assertFailure pure fixture
    let names = map digits (fixtureIds values)
    (outcome, _) <- campaign (withActs suiteExecutable ((Nothing, SuiteAct names (Just (ExitedWith 0))) : [(Just name, SuiteAct [] (Just (ExitedWith 0))) | name <- names]) (layoutWorld values)) arguments
    snd (outcomeExit outcome) @?= InconclusiveResults

{- | The one selected mutant's run writes one byte more than the output cap, long before its deadline.
The campaign reports the mutant as @output-limit@, journals that ending, and exits with the status 2.
The native report gives the mutant that status and counts it in its summary.
-}
floodedMutant :: Assertion
floodedMutant = do
    values <- either assertFailure pure fixture
    (killed, _, _, _) <- mutantIds values
    let flooding = (layoutWorld values){worldOutputBytes = Map.singleton (mutantRunStandardOutput (mutantRunPaths (runDirectoryOf values) killed 1)) (outputLimitBytes + 1)}
        reported :: [ByteString.ByteString]
        reported = ["\"status\": \"output-limit\"", "\"output-limit\": 1,", "\"exit-code\": 2"]
    (outcome, after) <- campaign flooding (arguments <> ["--mutant", digits killed])
    (summaryLine outcome, exitStatusCode (snd (outcomeExit outcome)), mutantRuns after) @?= (["infector: 1 output-limit"], 2, [(suiteId, digits killed)])
    [(recordMutant record, recordObservation record) | record <- journalRecords after] @?= [(killed, RunObservation ExceededOutputLimit Witnessed)]
    case reportOf after of
        Just (RegularFile bytes) -> filter (`ByteString.isInfixOf` bytes) reported @?= reported
        _ -> assertFailure "expected the report"

{- | The fixture scores one third and leaves one result inconclusive.
The two thresholds straddle the exact score, so the status changes from 2 to 1 without another measurement.
-}
minimumScoreCampaign :: Assertion
minimumScoreCampaign = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    let report status = Just (annotatedReport values (ReportAnnotations Map.empty Map.empty Map.empty) BaselinePassed (Just status) (map snd (fixtureRecords values)) [[(suiteId, Killed)], [(suiteId, Survived)], [], [(suiteId, NotActivated)]])
    -- The default status as an explicit code writes the default report's bytes.
    (snd (outcomeExit first), reportOf afterFirst) @?= (UndetectedMutants, report UndetectedMutants)
    for_ [(["--min-score", "33.33333333333333333333"], "33.33333333333333333333", "meets", InconclusiveResults), (["--min-score=33.33333333333333333334"], "33.33333333333333333334", "falls below", UndetectedMutants), (["--min-score", "0", "--jobs=2"], "0", "meets", InconclusiveResults)] $ \(option, value, verdict, status) -> do
        (reused, afterReuse) <- campaign (nextCampaign 17 afterFirst) (arguments <> option)
        outcomeExit reused @?= (fst (outcomeExit first) <> ["infector: score 1/3 " <> verdict <> " the minimum of " <> value <> "%"], status)
        (mutantRuns afterReuse, reportOf afterReuse, Map.lookup (journalPath root) (worldEntries afterReuse)) @?= ([], report status, Map.lookup (journalPath root) (worldEntries afterFirst))
        (measured, afterMeasurement) <- campaign (layoutWorld values) (arguments <> option)
        (outcomeExit measured, reportOf afterMeasurement) @?= (outcomeExit reused, reportOf afterReuse)

-- | Check that a zero denominator preserves the status and that an interruption preserves the signal.
minimumScoreWithoutData :: Assertion
minimumScoreWithoutData = do
    values <- either assertFailure pure fixture
    binding <- directiveAt 2 "The order of ties can vary." (fixtureIds values)
    ignoring <- withDirectives layoutManifestPath [binding] (layoutWorld values)
    (ignored, _) <- campaign ignoring (arguments <> ["--min-score", "50"])
    outcomeExit ignored @?= (["infector: 4 ignored", "infector: score 0/0 has no data for the minimum of 50%"], GatePassed)
    let names = map digits (fixtureIds values)
        inconclusive = withActs suiteExecutable ((Nothing, SuiteAct names (Just (ExitedWith 0))) : [(Just name, SuiteAct [] (Just (ExitedWith 0))) | name <- names]) (layoutWorld values)
    (usual, afterUsual) <- campaign inconclusive arguments
    (scored, afterScored) <- campaign inconclusive (arguments <> ["--min-score=100"])
    outcomeExit scored @?= (fst (outcomeExit usual) <> ["infector: score 0/0 has no data for the minimum of 100%"], InconclusiveResults)
    reportOf afterScored @?= reportOf afterUsual
    (_, whole) <- campaign (layoutWorld values) arguments
    let cut = interruptedBefore Interrupt (waitsBeforeMutantRuns whole) (layoutWorld values)
    (interrupted, halted) <- campaign cut arguments
    (gated, haltedUnderMinimum) <- campaign cut (arguments <> ["--min-score", "0"])
    (gated, reportOf haltedUnderMinimum) @?= (interrupted, reportOf halted)
    snd (outcomeExit gated) @?= Interrupted Interrupt

noMutant :: Assertion
noMutant = do
    values <- either assertFailure pure fixture
    let world =
            withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 0)))] $
                withOutput "build/layout-0/build/Layout.infector.json" (Just (RegularFile (encodeManifest (manifestOf values (fixtureLayout values) "Layout" layoutSource [])))) (layoutWorld values)
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= GatePassed
    fst (outcomeExit outcome) @?= ["infector: 0 mutants selected"]
    [() | RanSuite{} <- worldLog after] @?= []

replay :: Assertion
replay = do
    values <- either assertFailure pure fixture
    (_, world) <- campaign (layoutWorld values) arguments
    let environments = [viewEnvironment view | RanSuite view _ _ <- worldLog world]
    length environments @?= 5
    [ (maybe False ((root </> "dist-infector/bin:") `isPrefixOf`) (lookup "PATH" environment), lookup "LANG" environment, lookup "HASKELL_DIST_DIR" environment)
      | environment <- environments
      ]
        @?= replicate 5 (True, Nothing, Just (root </> "dist-infector/build/layout-0"))

{- | A second campaign with @--fresh@, which reuses no record of the first.
It removes the journal's temporary file and empties the journal before anything else changes.
It then removes the first run, measures every mutant again, and journals each run in its own run.
-}
freshCampaign :: Assertion
freshCampaign = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    (second, afterSecond) <- campaign afterFirst{worldLog = []} (arguments <> ["--fresh"])
    directory <- case (first, [path | MadeNewDirectory path True <- worldLog afterSecond]) of
        (CampaignCompleted counts messages, [directory]) -> do
            assertBool "the second campaign has its own directory" (directory /= runDirectoryOf values)
            second @?= CampaignCompleted counts (map (Text.replace (Text.pack (runDirectoryOf values)) (Text.pack directory)) messages)
            pure directory
        _ -> assertFailure "expected a completed campaign and one new run directory"
    let RunId firstRun = fixtureRun values
    journalEvents afterSecond
        @?= [RemovedTemporary (journalPath root), WroteDurably (journalPath root) "" True, RemovedRuns (runsDirectory root) [Text.unpack (renderDigest firstRun)]]
            <> [Appended (journalPath root) line True | line <- appendedLines afterSecond]
    [path | Wrote path _ _ <- worldLog afterSecond, path == sessionFile values] @?= [sessionFile values]
    Map.member (runDirectoryOf values) (worldEntries afterSecond) @?= False
    length [() | RanSuite{} <- worldLog afterSecond] @?= 5
    [runDirectory root (recordRun record) | JournalEntry record <- journalOf afterSecond] @?= replicate 3 directory

-- | The requests that change the journal, its temporary file, or the runs directory, in their order.
journalEvents :: World -> [Event]
journalEvents world = reverse (filter changesJournal (worldLog world))
  where
    changesJournal :: Event -> Bool
    changesJournal event = case event of
        WroteDurably{} -> True
        RemovedTemporary{} -> True
        Appended{} -> True
        RemovedRuns{} -> True
        _ -> False

-- | The bytes of the appends that worked, in their order.
appendedLines :: World -> [ByteString.ByteString]
appendedLines world = [bytes | Appended _ bytes True <- reverse (worldLog world)]

-- | The lines of the world's journal, or none without a journal.
journalOf :: World -> [JournalLine]
journalOf world = case Map.lookup (journalPath root) (worldEntries world) of
    Just (RegularFile bytes) -> decodeJournal bytes
    _ -> []

-- | The world after a campaign, with its log emptied, no signal, and one salt of 16 bytes from this byte on for the next campaign.
nextCampaign :: Word8 -> World -> World
nextCampaign first world = world{worldLog = [], worldRandom = [ByteString.pack [first .. first + 15]], worldInterruption = Nothing, worldWaits = 0}

-- | The paths after @Test stdout: @ and @Test stderr: @ in a campaign's lines.
namedOutputs :: RunOutcome -> [FilePath]
namedOutputs outcome = [Text.unpack path | line <- fst (outcomeExit outcome), prefix <- ["Test stdout: ", "Test stderr: "], Just path <- [Text.stripPrefix prefix line]]

-- | The mutants that a campaign ran, by the order of the runs, each with its suite.
mutantRuns :: World -> [(Text, String)]
mutantRuns world = [(suiteOf (viewExecutable view), active) | RanSuite view _ _ <- reverse (worldLog world), Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]]

{- | The first campaign of the default project journals each run of a mutant as one record, appended after the run's observation and before the next run.
Each record names its mutant, its suite, the digest of the suite's executable, the campaign's run, the suite's number, and the observation.
-}
journalsEachRun :: Assertion
journalsEachRun = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    (_, world) <- campaign (layoutWorld values) arguments
    let measured = sortOn fst [(killed, RunObservation Failed Witnessed), (survived, RunObservation Passed Witnessed), (notActivated, RunObservation Passed Unwitnessed)]
        records = [record | JournalEntry record <- journalOf world]
    concatMap shown (reverse (worldLog world)) @?= ["baseline", "baseline"] <> concat [[digits mutant, journalPath root] | (mutant, _) <- measured]
    length records @?= length (journalOf world)
    [(recordMutant record, recordSuite record, recordExecutable record, recordRun record, recordNumber record, recordObservation record) | record <- records]
        @?= [(mutant, suiteId, digestOf "suite executable\n", fixtureRun values, 1, observation) | (mutant, observation) <- measured]
    Map.lookup (journalPath root) (worldEntries world) @?= Just (RegularFile (ByteString.concat [bytes | Appended _ bytes True <- reverse (worldLog world)]))
  where
    shown :: Event -> [String]
    shown event = case event of
        RanSuite view _ _ -> [fromMaybe "baseline" (lookup "INFECTOR_ACTIVE" (viewEnvironment view))]
        Appended path _ _ -> [path]
        _ -> []

{- | A second campaign of the unchanged project, which runs both baselines and reuses every record of the first.
It runs no mutant, removes only an earlier run that no record names, leaves the journal's bytes unchanged, and ends exactly as the first, its lines included.
Every output file that its lines name still exists.
-}
resumedCampaign :: Assertion
resumedCampaign = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    (second, afterSecond) <- campaign (withEntry (runsDirectory root </> "aaaaaaaaaaaaaaaa") (Just Directory) (nextCampaign 17 afterFirst)) arguments
    second @?= first
    assertBool "expected the not-activated mutant's output files among the lines" (not (null (namedOutputs second)))
    [path | path <- namedOutputs second, not (Map.member path (worldEntries afterSecond))] @?= []
    (mutantRuns afterSecond, length [() | RanSuite{} <- worldLog afterSecond]) @?= ([], 2)
    [names | RemovedRuns _ names <- worldLog afterSecond] @?= [["aaaaaaaaaaaaaaaa"]]
    [path | Wrote path _ _ <- worldLog afterSecond, path == journalPath root] @?= []
    [() | Appended{} <- worldLog afterSecond] @?= []
    Map.lookup "/work/report.json" (worldEntries afterSecond) @?= Just (expectedReportEntry values)
    -- The plan of the first campaign makes the second one ask cabal for its dry run first.
    progressLog afterSecond
        @?= [ "cabal"
            , "cabal"
            , "infector: checking the build's mutants"
            , "infector: running 1 suite twice without a mutation"
            , "run layout:test:layout-test"
            , "run layout:test:layout-test"
            , "infector: baseline layout:test:layout-test 0.0 s, deadline 5.0 s"
            , "infector: 4 mutants selected: 3 to measure, 1 not-reached"
            , "infector: the journal decides 3 of the 3 mutants to measure"
            ]
  where
    expectedReportEntry :: Fixture -> Entry
    expectedReportEntry values = RegularFile (expectedReport values)

{- | A second campaign after another tool and another value that cabal adds, which reuses no record.
One line names both inputs, and the journal keeps the first campaign's records until the second has appended its own.
After its last run, the campaign writes the journal with only its own records, and then it removes the first run, which no record names anymore.
-}
changedInputs :: Assertion
changedInputs = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    let changed = withCabal (\cabal -> cabal{cabalAdded = ("HASKELL_DIST_DIR", root </> "dist-infector/build/layout-1")}) (withEntry "/work/bin/infector" (Just (RegularFile "another infector\n")) (nextCampaign 17 afterFirst))
    (second, afterSecond) <- campaign changed arguments
    summaryLine second @?= summaryLine first
    [Text.take 15 line | line <- progressLog afterSecond, any (`Text.isPrefixOf` line) ["infector: these", "infector: the journal", "infector: ["]]
        @?= ["infector: these", "infector: [1/3]", "infector: [2/3]", "infector: [3/3]"]
    [line | line <- progressLog afterSecond, "infector: these" `Text.isPrefixOf` line] @?= ["infector: these inputs changed since the journal: tool, environment"]
    length (mutantRuns afterSecond) @?= 3
    let RunId firstRun = fixtureRun values
        appended = appendedLines afterSecond
    length appended @?= 3
    journalEvents afterSecond
        @?= [RemovedTemporary (journalPath root)]
            <> [Appended (journalPath root) line True | line <- appended]
            <> [WroteDurably (journalPath root) (ByteString.concat appended) True, RemovedRuns (runsDirectory root) [Text.unpack (renderDigest firstRun)]]
    let directories = [directory | MadeNewDirectory directory True <- worldLog afterSecond]
    [runDirectory root (recordRun record) | JournalEntry record <- journalOf afterSecond] @?= concat (replicate 3 directories)

{- | Each second campaign changes the executable, the compiler's @abi-tag@, a variable that cabal adds, a mutable source without mutants, or the plugin build.
The compiler cases change or remove only the tag while the project uses an explicit plugin registration.
Each reuses no record, runs every mutant again, and ends as the first, and its one line names the inputs that the change reaches.
A manifest records its source's hash and the plugin that wrote it, so the lines of the edit and of the plugin name the manifests too.
-}
eachInputAlone :: Assertion
eachInputAlone = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    let edited = otherSource <> "-- edited\n"
        otherPlugin manifest = encodeManifest manifest{manifestPlugin = PluginIdentity "0" (digestOf "another plugin build")}
        changes :: [(World -> World, Text)]
        changes =
            [ (withEntry "/work/bin/infector" (Just (RegularFile "another infector\n")), "tool")
            , (withCabal (\cabal -> cabal{cabalAbiTag = Just "ghc-9.8.4-9d84"}), "compiler")
            , (withCabal (\cabal -> cabal{cabalAbiTag = Nothing}), "compiler")
            , (withCabal (\cabal -> cabal{cabalAdded = ("HASKELL_DIST_DIR", root </> "dist-infector/build/layout-1")}), "environment")
            , (withEntry (root </> "src/Other.hs") (Just (RegularFile edited)) . withOutput "build/layout-0/build/Other.infector.json" (Just (RegularFile (encodeManifest (manifestOf values (fixtureOther values) "Other" edited [])))), "manifests, sources")
            ,
                ( withOutput "build/layout-0/build/Other.infector.json" (Just (RegularFile (otherPlugin (manifestOf values (fixtureOther values) "Other" otherSource []))))
                    . withOutput "build/layout-0/build/Layout.infector.json" (Just (RegularFile (otherPlugin (manifestOf values (fixtureLayout values) "Layout" layoutSource (map fst (fixtureRecords values))))))
                , "plugin, manifests"
                )
            ]
    for_ changes $ \(change, named) -> do
        (second, afterSecond) <- campaign (change (nextCampaign 17 afterFirst)) arguments
        (named, snd (outcomeExit second), summaryLine second, length (mutantRuns afterSecond)) @?= (named, snd (outcomeExit first), summaryLine first, 3)
        [line | line <- progressLog afterSecond, any (`Text.isPrefixOf` line) ["infector: the ", "infector: these"]] @?= ["infector: these inputs changed since the journal: " <> named]

-- | The last line of a campaign, which holds its counts.
summaryLine :: RunOutcome -> [Text]
summaryLine outcome = take 1 (reverse (fst (outcomeExit outcome)))

{- | A second campaign of the project of two suites after the executable of @layout:test:layout-doctests@ changed.
The survived mutant ran only in the other suite, so the journal decides it, and the killed and the not-activated mutant run again in the changed suite alone.
The records of the unchanged suite still name the first run, which stays.
-}
changedSuite :: Assertion
changedSuite = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    (first, afterFirst) <- campaign (twoSuiteScenario values) arguments
    (second, afterSecond) <- campaign (withOutput "build/layout-doctests/layout-doctests" (Just (RegularFile "another suite executable\n")) (nextCampaign 17 afterFirst)) arguments
    snd (outcomeExit second) @?= snd (outcomeExit first)
    summaryLine second @?= summaryLine first
    Map.lookup "/work/report.json" (worldEntries afterSecond) @?= Map.lookup "/work/report.json" (worldEntries afterFirst)
    mutantRuns afterSecond @?= [(doctestsId, digits mutant) | mutant <- sort [killed, notActivated]]
    [line | line <- progressLog afterSecond, any (`Text.isPrefixOf` line) ["infector: the ", "infector: ["]]
        @?= ["infector: the journal decides 1 of the 3 mutants to measure", "infector: the executable of 1 suite changed since the journal: layout:test:layout-doctests"]
            <> ["infector: [" <> position <> "/3] " <> status <> " src/Layout.hs:" <> line <> ":9 " <> renderMutantId mutant <> " " <> time | (position, (mutant, status, line, time)) <- zip ["2", "3"] (sortOn (\(mutant, _, _, _) -> mutant) [(killed, "killed", "3", "0.0 s"), (notActivated, "not-activated", "9", "0.0 s")])]
    [() | RemovedRuns{} <- worldLog afterSecond] @?= []
    [path | path <- namedOutputs second, not (Map.member path (worldEntries afterSecond))] @?= []
    let records = [record | JournalEntry record <- journalOf afterSecond]
        secondRun = [directory | MadeNewDirectory directory True <- worldLog afterSecond]
    sort [(recordMutant record, recordSuite record, [runDirectory root (recordRun record)]) | record <- records]
        @?= sort ([(survived, suiteId, [runDirectoryOf values]), (notActivated, suiteId, [runDirectoryOf values])] <> [(mutant, doctestsId, secondRun) | mutant <- [killed, notActivated]])

{- | A campaign of the survived mutant alone after a full campaign, and then another full campaign.
The requested mutant runs although the journal holds its record, and the third campaign takes the newer record and runs nothing.
-}
requestedMutant :: Assertion
requestedMutant = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    (_, afterSecond) <- campaign (nextCampaign 17 afterFirst) (arguments <> ["--mutant", digits survived])
    mutantRuns afterSecond @?= [(suiteId, digits survived)]
    [line | line <- progressLog afterSecond, "infector: the journal" `Text.isPrefixOf` line] @?= []
    (third, afterThird) <- campaign (nextCampaign 33 afterSecond) arguments
    snd (outcomeExit third) @?= snd (outcomeExit first)
    summaryLine third @?= summaryLine first
    mutantRuns afterThird @?= []
    [line | line <- progressLog afterThird, "infector: the journal" `Text.isPrefixOf` line] @?= ["infector: the journal decides 3 of the 3 mutants to measure"]
    [path | path <- namedOutputs third, not (Map.member path (worldEntries afterThird))] @?= []
    [() | RemovedRuns{} <- worldLog afterSecond <> worldLog afterThird] @?= []
    let secondRun = [directory | MadeNewDirectory directory True <- worldLog afterSecond]
    sort [(recordMutant record, [runDirectory root (recordRun record)]) | JournalEntry record <- journalOf afterThird]
        @?= sort [(killed, [runDirectoryOf values]), (survived, secondRun), (notActivated, [runDirectoryOf values])]

{- | A campaign with @--mutate-package@ for the project's only package after a full campaign.
The selection builds the same session, so the journal decides every measured mutant, no line names a changed input, and the campaign runs no mutant.
-}
selectedPackage :: Assertion
selectedPackage = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    (second, afterSecond) <- campaign (nextCampaign 17 afterFirst) (arguments <> ["--mutate-package", "layout"])
    snd (outcomeExit second) @?= snd (outcomeExit first)
    summaryLine second @?= summaryLine first
    mutantRuns afterSecond @?= []
    [line | line <- progressLog afterSecond, any (`Text.isPrefixOf` line) ["infector: the ", "infector: these", "infector: ["]] @?= ["infector: the journal decides 3 of the 3 mutants to measure"]
    [() | RemovedRuns{} <- worldLog afterSecond] @?= []

{- | Four campaigns that alternate between the second suite alone and both suites.
The second campaign runs only the mutants that lack a record of the first suite, and the last two take every result from the journal.
-}
selectionsShareJournal :: Assertion
selectionsShareJournal = do
    values <- either assertFailure pure fixture
    (killed, _, _, notActivated) <- mutantIds values
    let selected = arguments <> ["--suite", Text.unpack suiteId]
    (alone, afterAlone) <- campaign (twoSuiteScenario values) selected
    (both, afterBoth) <- campaign (nextCampaign 17 afterAlone) arguments
    (aloneAgain, afterAloneAgain) <- campaign (nextCampaign 33 afterBoth) selected
    (bothAgain, afterBothAgain) <- campaign (nextCampaign 49 afterAloneAgain) arguments
    (aloneAgain, bothAgain) @?= (alone, both)
    map mutantRuns [afterBoth, afterAloneAgain, afterBothAgain] @?= [[(doctestsId, digits mutant) | mutant <- sort [killed, notActivated]], [], []]

{- | A journal with a line that isn't JSON, a record of another format, and a last line without its line feed, among the first campaign's records.
Before anything else changes, the campaign cuts off the incomplete last line and keeps every byte before it.
It reuses every record, and after its measurement it writes the journal again with exactly those records.
-}
damagedJournal :: Assertion
damagedJournal = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    recorded <- case Map.lookup (journalPath root) (worldEntries afterFirst) of
        Just (RegularFile bytes) -> pure bytes
        _ -> assertFailure "expected the first campaign's journal"
    let (firstLine, rest) = ByteString.breakSubstring "\n" recorded
        complete = firstLine <> "\nnot a record\n{\"format\":2}\n" <> ByteString.drop 1 rest
    (second, afterSecond) <- campaign (withEntry (journalPath root) (Just (RegularFile (complete <> "{\"format\":1,\"mut"))) (nextCampaign 17 afterFirst)) arguments
    second @?= first
    mutantRuns afterSecond @?= []
    journalEvents afterSecond @?= [RemovedTemporary (journalPath root), WroteDurably (journalPath root) complete True, WroteDurably (journalPath root) recorded True]

{- | A second campaign that can't read its journal, which writes a line, takes none of the journal's records, and leaves the journal and the first run in place.
The journal refuses the append of the first run's record, so the campaign ends with the status 5 and the journal's path.
A third campaign with @--fresh@ empties the journal, removes the first run, and measures every mutant again.
-}
unreadableJournal :: Assertion
unreadableJournal = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    (second, afterSecond) <- campaign (withEntry (journalPath root) (Just Unreadable) (nextCampaign 17 afterFirst)) arguments
    second @?= stopped (UnwritableFile (journalPath root))
    take 3 (progressLog afterSecond) @?= ["cabal", "infector: can't read the journal " <> Text.pack (journalPath root) <> ", so this campaign takes none of its records", "cabal"]
    length (mutantRuns afterSecond) @?= 1
    map withoutBytes (journalEvents afterSecond) @?= [RemovedTemporary (journalPath root), Appended (journalPath root) "" False]
    (Map.lookup (journalPath root) (worldEntries afterSecond), Map.lookup (runDirectoryOf values) (worldEntries afterSecond)) @?= (Just Unreadable, Just Directory)
    (third, afterThird) <- campaign (nextCampaign 33 afterSecond) (arguments <> ["--fresh"])
    summaryLine third @?= summaryLine first
    let earlier = runDirectoryOf values : [directory | MadeNewDirectory directory True <- worldLog afterSecond]
    [map (runsDirectory root </>) names | RemovedRuns _ names <- worldLog afterThird] @?= [sort earlier]
    length (journalRecords afterThird) @?= 3
  where
    withoutBytes :: Event -> Event
    withoutBytes event = case event of
        Appended path _ appended -> Appended path "" appended
        _ -> event

{- | A first campaign that can't write its journal, which ends after its first run of a mutant, and a campaign with @--fresh@, which ends before cabal.
Neither leaves a journal.
-}
unwritableJournal :: Assertion
unwritableJournal = do
    values <- either assertFailure pure fixture
    let world = (layoutWorld values){worldUnwritable = Set.singleton (journalPath root)}
    results <- traverse (campaign world) [arguments, arguments <> ["--fresh"]]
    [(outcome, length (mutantRuns after), ranCabal after, Map.lookup (journalPath root) (worldEntries after)) | (outcome, after) <- results]
        @?= [(stopped (UnwritableFile (journalPath root)), 1, True, Nothing), (stopped (UnwritableFile (journalPath root)), 0, False, Nothing)]
    fst (outcomeExit (stopped (UnwritableFile (journalPath root)))) @?= ["infector: can't write " <> Text.pack (journalPath root)]

{- | A first campaign whose journal can take its first record and half of the second, as a disk that fills up does.
The second append puts what fits and answers false, so the campaign ends with the status 5 and the journal's path.
The next campaign cuts off the incomplete line before anything else changes, takes the first record, and runs only the other two mutants.
-}
fullDisk :: Assertion
fullDisk = do
    values <- either assertFailure pure fixture
    (first, reference) <- campaign (layoutWorld values) arguments
    (recorded, torn) <- case appendedLines reference of
        recorded : torn : _ -> pure (recorded, ByteString.take (ByteString.length torn `div` 2) torn)
        _ -> assertFailure "expected the records of three runs"
    (full, afterFull) <- campaign (layoutWorld values){worldCapacity = Map.singleton (journalPath root) (ByteString.length (recorded <> torn))} arguments
    (full, length (mutantRuns afterFull), Map.lookup (journalPath root) (worldEntries afterFull)) @?= (stopped (UnwritableFile (journalPath root)), 2, Just (RegularFile (recorded <> torn)))
    (second, afterSecond) <- campaign (nextCampaign 17 afterFull){worldCapacity = Map.empty} arguments
    (snd (outcomeExit second), summaryLine second) @?= (snd (outcomeExit first), summaryLine first)
    take 2 (journalEvents afterSecond) @?= [RemovedTemporary (journalPath root), WroteDurably (journalPath root) recorded True]
    taken <- case decodeJournal recorded of
        [JournalEntry record] -> pure (digits (recordMutant record))
        _ -> assertFailure "expected one record in the first line"
    (length (mutantRuns afterSecond), taken `elem` map snd (mutantRuns afterSecond)) @?= (2, False)

-- | The records of the world's journal, in its order.
journalRecords :: World -> [JournalRecord]
journalRecords world = [record | JournalEntry record <- journalOf world]

-- | The report at @/work/report.json@ after a campaign.
reportOf :: World -> Maybe Entry
reportOf world = Map.lookup "/work/report.json" (worldEntries world)

-- | Baseline clock readings of 4 and 2 seconds, which give the deadline of 12 seconds.
longBaselines :: World -> World
longBaselines world = world{worldClock = map (* 1000000000) [40, 44, 80, 82]}

{- | A first campaign whose baselines give the deadline of 5 seconds, in which the survived mutant's run takes 7 seconds and times out.
A second campaign whose baselines give the deadline of 12 seconds runs that mutant again, since its record's deadline is shorter, and the run ends before the deadline.
The second campaign ends as one that measured every mutant under that deadline.
-}
timedOutUnderLongerDeadline :: Assertion
timedOutUnderLongerDeadline = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let slow = (layoutWorld values){worldDurations = Map.singleton (digits survived) 7000000000}
    (_, afterFirst) <- campaign slow arguments
    (reference, afterReference) <- campaign (longBaselines slow) arguments
    assertBool "expected the first campaign's report to differ from that of the longer deadline" (reportOf afterFirst /= reportOf afterReference)
    (second, afterSecond) <- campaign (longBaselines (nextCampaign 17 afterFirst)) arguments
    mutantRuns afterSecond @?= [(suiteId, digits survived)]
    (snd (outcomeExit second), summaryLine second, reportOf afterSecond) @?= (snd (outcomeExit reference), summaryLine reference, reportOf afterReference)

{- | A first campaign whose baselines give the deadline of 12 seconds, in which the survived mutant's run takes 7 seconds and ends before the deadline.
A second campaign whose baselines give the deadline of 5 seconds runs that mutant again, since its record's time exceeds that deadline, and the run times out.
The second campaign ends as one that measured every mutant under that deadline.
-}
finishedUnderShorterDeadline :: Assertion
finishedUnderShorterDeadline = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let slow = (layoutWorld values){worldDurations = Map.singleton (digits survived) 7000000000}
    (_, afterFirst) <- campaign (longBaselines slow) arguments
    (reference, afterReference) <- campaign slow arguments
    assertBool "expected the first campaign's report to differ from that of the shorter deadline" (reportOf afterFirst /= reportOf afterReference)
    (second, afterSecond) <- campaign (nextCampaign 17 afterFirst) arguments
    mutantRuns afterSecond @?= [(suiteId, digits survived)]
    (snd (outcomeExit second), summaryLine second, reportOf afterSecond) @?= (snd (outcomeExit reference), summaryLine reference, reportOf afterReference)

{- | The survived mutant's run takes 7 seconds under baselines that give the default deadline of 5 seconds, so its first record is a timeout.
A campaign with a floor of 12 seconds runs that mutant alone again, since its record's deadline is shorter, and the next campaign with that floor runs none.
A campaign with a floor of 6 seconds then runs the mutant again, since its record's time exceeds that deadline.
Each of the two ends as a first campaign under its options does.
-}
recordsUnderTimeoutOptions :: Assertion
recordsUnderTimeoutOptions = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let slow = (layoutWorld values){worldDurations = Map.singleton (digits survived) 7000000000}
        longer = arguments <> ["--timeout-floor", "12"]
        shorter = arguments <> ["--timeout-factor", "1", "--timeout-floor", "6"]
        ended :: (RunOutcome, World) -> (ExitStatus, [Text], Maybe Entry)
        ended (outcome, world) = (snd (outcomeExit outcome), summaryLine outcome, reportOf world)
    (_, afterFirst) <- campaign slow arguments
    longerReference <- campaign slow longer
    shorterReference <- campaign slow shorter
    second@(_, afterSecond) <- campaign (nextCampaign 17 afterFirst) longer
    (_, afterThird) <- campaign (nextCampaign 33 afterSecond) longer
    fourth@(_, afterFourth) <- campaign (nextCampaign 49 afterThird) shorter
    map mutantRuns [afterSecond, afterThird, afterFourth] @?= [[(suiteId, digits survived)], [], [(suiteId, digits survived)]]
    (ended second, ended fourth) @?= (ended longerReference, ended shorterReference)
    assertBool "expected the two floors to give different reports" (reportOf afterSecond /= reportOf afterFourth)

{- | Three campaigns of the project of two suites, where the second can't read the executable of @layout:test:layout-doctests@.
The second campaign's line names that suite as one whose executable the campaign can't read.
That campaign runs the suite's mutants again without a record of their runs.
It keeps the first campaign's records of that suite.
The third campaign reads the executable again, so it takes every record and runs no mutant.
-}
unreadableSuiteExecutable :: Assertion
unreadableSuiteExecutable = do
    values <- either assertFailure pure fixture
    (killed, _, _, notActivated) <- mutantIds values
    let doctests :: FilePath
        doctests = "build/layout-doctests/layout-doctests"
    (first, afterFirst) <- campaign (twoSuiteScenario values) arguments
    (second, afterSecond) <- campaign (withOutput doctests (Just Unreadable) (nextCampaign 17 afterFirst)) arguments
    [line | line <- progressLog afterSecond, "infector: the " `Text.isPrefixOf` line]
        @?= ["infector: the journal decides 1 of the 3 mutants to measure", "infector: the executable of 1 suite changed since the journal or can't be read: layout:test:layout-doctests (can't be read)"]
    mutantRuns afterSecond @?= [(doctestsId, digits mutant) | mutant <- sort [killed, notActivated]]
    [() | Appended{} <- worldLog afterSecond] @?= []
    (snd (outcomeExit second), summaryLine second, reportOf afterSecond) @?= (snd (outcomeExit first), summaryLine first, reportOf afterFirst)
    (third, afterThird) <- campaign (withOutput doctests (Just (RegularFile "suite executable\n")) (nextCampaign 33 afterSecond)) arguments
    mutantRuns afterThird @?= []
    [line | line <- progressLog afterThird, "infector: the " `Text.isPrefixOf` line] @?= ["infector: the journal decides 3 of the 3 mutants to measure"]
    (snd (outcomeExit third), summaryLine third, reportOf afterThird) @?= (snd (outcomeExit first), summaryLine first, reportOf afterFirst)

{- | A second campaign after the first run's entry in the runs directory became a regular file.
Another second campaign after the entry became a symbolic link to a directory with the run's files.
Neither entry counts as the run, so each campaign takes no record, measures every mutant again, and every output file that its lines name exists.
At its end, the campaign drops the records that name the entry and removes the entry, a link without its target.
-}
runEntryOfOtherKind :: Assertion
runEntryOfOtherKind = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    let run = runDirectoryOf values
        kept = "/work/kept" :: FilePath
        below = [(path, entry) | (path, entry) <- Map.toList (worldEntries afterFirst), (run <> "/") `isPrefixOf` path]
        withoutRun world = world{worldEntries = Map.filterWithKey (\path _ -> path /= run && not ((run <> "/") `isPrefixOf` path)) (worldEntries world)}
        asFile = withEntry run (Just (RegularFile "run\n")) . withoutRun
        asLink world = foldr (\(path, entry) -> withEntry (kept <> drop (length run) path) (Just entry)) (withEntry kept (Just Directory) (withEntry run (Just (SymbolicLink kept)) (withoutRun world))) below
    for_ [("a regular file", asFile), ("a symbolic link", asLink)] $ \(kind, change) -> do
        (second, afterSecond) <- campaign (change (nextCampaign 17 afterFirst)) arguments
        let secondRun = [directory | MadeNewDirectory directory True <- worldLog afterSecond]
        assertBool ("expected a named output file after " <> kind) (not (null (namedOutputs second)))
        (kind, length (mutantRuns afterSecond), [path | path <- namedOutputs second, Map.notMember path (worldEntries afterSecond)]) @?= (kind, 3, [])
        (summaryLine second, reportOf afterSecond) @?= (summaryLine first, reportOf afterFirst)
        (kind, Map.lookup run (worldEntries afterSecond), [runDirectory root (recordRun record) | record <- journalRecords afterSecond]) @?= (kind, Nothing, concat (replicate 3 secondRun))
    (_, afterLinked) <- campaign (asLink (nextCampaign 17 afterFirst)) arguments
    [path | (path, _) <- below, Map.notMember (kept <> drop (length run) path) (worldEntries afterLinked)] @?= []

{- | A first campaign, and then a campaign after a change of the infector executable, as a temporary edit makes, stopped after each of its requests.
The stopped campaign starts once from the first campaign's journal and once from that journal with a torn last line, which it cuts off before its first run.
At every stop, every record in the journal names a run that's a directory.
Until the stopped campaign has journaled all its runs, every record of the first campaign stays, and a campaign with the first executable takes them all and runs no mutant.
-}
stoppedUnderOtherInputs :: Assertion
stoppedUnderOtherInputs = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    recorded <- case Map.lookup (journalPath root) (worldEntries afterFirst) of
        Just (RegularFile bytes) -> pure bytes
        _ -> assertFailure "expected the first campaign's journal"
    let earlier = journalRecords afterFirst
        program = runCampaign ':' arguments
        journals :: [(String, ByteString.ByteString)]
        journals = [("whole", recorded), ("torn", recorded <> "{\"format\":1,\"mut")]
    for_ journals $ \(journal, bytes) -> do
        let edited = withEntry (journalPath root) (Just (RegularFile bytes)) (withEntry "/work/bin/infector" (Just (RegularFile "edited infector\n")) (nextCampaign 17 afterFirst))
        total <- either assertFailure pure (requestCount edited program)
        (_, unstopped) <- either assertFailure pure (interruptAfter total edited program)
        (journal, take 2 (journalEvents unstopped)) @?= (journal, take 2 (RemovedTemporary (journalPath root) : [WroteDurably (journalPath root) recorded True | journal == "torn"] <> [event | event@Appended{} <- journalEvents unstopped]))
        for_ [0 .. total] $ \stop -> do
            (_, halted) <- either assertFailure pure (interruptAfter stop edited program)
            let records = journalRecords halted
                appended = length [() | Appended _ _ True <- worldLog halted]
            (journal, stop, [runDirectory root (recordRun record) | record <- records, Map.lookup (runDirectory root (recordRun record)) (worldEntries halted) /= Just Directory]) @?= (journal, stop, [])
            if all (`elem` records) earlier
                then do
                    (resumed, afterResumed) <- campaign (withEntry "/work/bin/infector" (Just (RegularFile "infector executable\n")) (nextCampaign 33 halted)) arguments
                    (journal, stop, mutantRuns afterResumed, summaryLine resumed, reportOf afterResumed) @?= (journal, stop, [], summaryLine first, reportOf afterFirst)
                else (journal, stop, appended) @?= (journal, stop, 3)

{- | The project of two suites with poisoned bytes for the infector executable or for the first suite's executable.
The program digests each executable at once after its read, so the poison ends the program before it asks for the next executable's bytes.
A program that kept the bytes of every executable until it digested them all would ask for the second suite's executable first.
-}
digestsOneAtATime :: Assertion
digestsOneAtATime = do
    values <- either assertFailure pure fixture
    let poisoned :: Entry
        poisoned = RegularFile (error "digested")
        cases :: [(String, World -> World, [FilePath])]
        cases =
            [ ("the infector executable", withEntry "/work/bin/infector" (Just poisoned), [cabalSpelling root doctestsExecutable, doctestsExecutable])
            , ("the first suite's executable", withOutput "build/layout-doctests/layout-doctests" (Just poisoned), [cabalSpelling root suiteExecutable, suiteExecutable])
            ]
    for_ cases $ \(what, poison, nextReads) -> do
        let world = poison (twoSuiteScenario values)
            stepFrom :: Int -> IO ()
            stepFrom stop = do
                result <- try (evaluate (interruptAfter stop world (runCampaign ':' arguments)))
                case result of
                    Left (ErrorCall message)
                        | message == "digested" -> pure ()
                        | otherwise -> assertFailure message
                    Right (Left refusal) -> assertFailure refusal
                    Right (Right (finished, halted))
                        | not (null [() | ReadBytes path <- worldLog halted, path `elem` nextReads]) -> assertFailure ("the program read the next executable before it digested " <> what)
                        | isJust finished -> assertFailure ("the program finished without digesting " <> what)
                        | otherwise -> stepFrom (stop + 1)
        stepFrom 0

{- | An earlier run that's a regular file, and one that's a symbolic link to a directory with a file below it.
The campaign removes both entries and leaves the link's target with everything below it.
-}
earlierRunsOfAnyKind :: Assertion
earlierRunsOfAnyKind = do
    values <- either assertFailure pure fixture
    let runs = runsDirectory root
        target = "/work/kept" :: FilePath
        entries =
            [ (root </> "dist-infector", Directory)
            , (root </> "dist-infector/infector", Directory)
            , (runs, Directory)
            , (runs </> fileRun, RegularFile "run\n")
            , (runs </> linkRun, SymbolicLink target)
            , (target, Directory)
            , (target </> "captures", Directory)
            , (target </> "captures/kept.json", RegularFile "{}")
            ]
        world = foldr (\(path, entry) -> withEntry path (Just entry)) (layoutWorld values) entries
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    [names | RemovedRuns _ names <- worldLog after] @?= [[fileRun, linkRun]]
    [Map.lookup path (worldEntries after) | path <- [runs </> fileRun, runs </> linkRun, target, target </> "captures", target </> "captures/kept.json"]]
        @?= [Nothing, Nothing, Just Directory, Just Directory, Just (RegularFile "{}")]
  where
    fileRun :: FilePath
    fileRun = "0123456789abcdef"

    linkRun :: FilePath
    linkRun = "fedcba9876543210"

{- | A library whose source directories are @.@, @./src@, and @../shared@, with one module in each.
The program asks for the canonical path of each file in its own spelling, and the canonical paths make the session.
Cabal checks that session, and the campaign completes without mutants.
-}
sourceDirectorySpellings :: Assertion
sourceDirectorySpellings = do
    values <- either assertFailure pure fixture
    let shared = "/work/shared" :: FilePath
        sources :: [(FilePath, FilePath, Text.Text, ByteString.ByteString)]
        sources =
            [ ("Top.hs", root </> "Top.hs", "Top", "module Top where\n")
            , ("src/Layout.hs", root </> "src/Layout.hs", "Layout", layoutSource)
            , ("../shared/Shared.hs", shared </> "Shared.hs", "Shared", "module Shared where\n")
            ]
        description =
            encodeUtf8 . Text.unlines $
                [ "cabal-version: 3.0"
                , "name: layout"
                , "version: 0"
                , "library"
                , "  exposed-modules: Top Layout Shared"
                , "  hs-source-dirs: . ./src ../shared"
                , "  build-depends: base"
                , "  default-language: Haskell2010"
                , "test-suite layout-test"
                , "  type: exitcode-stdio-1.0"
                , "  main-is: Main.hs"
                , "  hs-source-dirs: test"
                , "  build-depends: base, layout"
                , "  default-language: Haskell2010"
                ]
    rootPath <- maybe (assertFailure "expected an absolute root") pure (parseAbsolutePath (Text.pack root))
    files <- traverse (\(_, canonical, _, _) -> maybe (assertFailure "expected an absolute source") pure (parseAbsolutePath (Text.pack canonical))) sources
    encoded <- either (assertFailure . show) (pure . encodeSession) (session rootPath (Set.fromList files))
    manifests <-
        traverse
            ( \(relative, _, name, bytes) -> do
                path <- either (assertFailure . show) pure (parseSourcePath (Text.pack relative))
                pure ("build/layout-0/build/" <> Text.unpack name <> ".infector.json", RegularFile (encodeManifest ((manifestOf values path name bytes []){manifestSession = sessionDigest encoded})))
            )
            sources
    let entries = [(root </> "layout.cabal", RegularFile description), (shared, Directory)] <> [(canonical, RegularFile bytes) | (_, canonical, _, bytes) <- sources]
        world =
            withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 0)))]
                . withCabal (\cabal -> cabal{cabalSession = encoded, cabalOutputs = ("cache/plan.json", RegularFile (planWith [("layout-test", suiteExecutable)])) : ("build/layout-test/layout-test", RegularFile "suite executable\n") : manifests})
                $ foldr (\(path, entry) -> withEntry path (Just entry)) (layoutWorld values) entries
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= GatePassed
    [path | ResolvedPath path <- takeWhile (not . isCabal) (reverse (worldLog after))] @?= [root </> "../shared/Shared.hs", root </> "./src/Layout.hs", root </> "Top.hs"]

{- | The world's cabal starts each suite spelled with @/./@ after the package's directory, as the real cabal does, while the plan keeps the plain @bin-file@.
The campaign completes, and every run of the suite and the report hold cabal's spelling.
-}
spelledRuns :: Assertion
spelledRuns = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    let executables = [viewExecutable view | RanSuite view _ _ <- worldLog world]
    (null executables, filter (/= cabalSpelling root suiteExecutable) executables) @?= (False, [])
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReport values))

{- | A plan whose @bin-file@ is a symbolic link to the suite's executable, while cabal starts the executable itself.
The two paths name one file only through the link, so only a match by canonical path completes the campaign.
The runs and the report keep cabal's spelling of the executable, and never the link.
-}
linkedBinFile :: Assertion
linkedBinFile = do
    values <- either assertFailure pure fixture
    let link :: FilePath
        link = "/work/links/layout-test"
        linked =
            withOutput "cache/plan.json" (Just (RegularFile (planWith [("layout-test", link)])))
                . withEntry "/work/links" (Just Directory)
                . withEntry link (Just (SymbolicLink suiteExecutable))
    (outcome, world) <- campaign (linked (layoutWorld values)) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    let executables = [viewExecutable view | RanSuite view _ _ <- worldLog world]
    (null executables, filter (/= cabalSpelling root suiteExecutable) executables) @?= (False, [])
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReport values))

{- | Cabal passes the suite's executable as a relative path, from the package's directory, which is the capture's working directory.
The campaign ends with the failure of a capture with a relative executable, which names the capture file and the executable.
The program decides that failure before it asks for any canonical path after cabal, so no such request reaches the world.
-}
relativeExecutable :: Assertion
relativeExecutable = do
    values <- either assertFailure pure fixture
    let relative :: FilePath
        relative = "dist-infector/build/layout-test/layout-test"
        world = withCabal (\cabal -> cabal{cabalSuites = [(relative, options, package) | (_, options, package) <- cabalSuites cabal]}) (layoutWorld values)
    (outcome, after) <- campaign world arguments
    outcome @?= stopped (CaptureWithRelativeExecutable (runDirectoryOf values </> "captures" </> captureName relative <> ".json") (Text.pack relative))
    [path | ResolvedPath path <- dropWhile (not . isCabal) (reverse (worldLog after))] @?= []

-- | Whether an event is the request that runs cabal.
isCabal :: Event -> Bool
isCabal event = case event of
    RanCabal{} -> True
    _ -> False

-- | A report whose path on the command line is relative, which names a file below the project root.
relativeReport :: Assertion
relativeReport = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) (take 6 arguments <> ["json=report.json"])
    snd (outcomeExit outcome) @?= UndetectedMutants
    Map.lookup (root </> "report.json") (worldEntries world) @?= Just (RegularFile (expectedReport values))

twoSuites :: Assertion
twoSuites = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    (outcome, world) <- campaign (twoSuiteScenario values) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    [ (suiteOf (viewExecutable view), active)
      | RanSuite view _ _ <- reverse (worldLog world)
      , Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]
      ]
        @?= concat [runs | (_, runs) <- sortOn fst [(killed, [(doctestsId, digits killed)]), (survived, [(suiteId, digits survived)]), (notActivated, [(doctestsId, digits notActivated), (suiteId, digits notActivated)])]]
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReportWithRuns values [(doctestsId, doctestsExecutable), (suiteId, suiteExecutable)] [[(doctestsId, Killed)], [(suiteId, Survived)], [], [(doctestsId, Survived), (suiteId, NotActivated)]]))

{- | The project of two suites where the killed mutant fails in the first suite, the survived mutant runs only in the second, and the not-activated mutant passes in both.
The not-activated mutant leaves a witness only in the first suite, so it runs in both.
-}
twoSuiteScenario :: Fixture -> World
twoSuiteScenario values = case map digits (fixtureIds values) of
    [killed, survived, _, notActivated] ->
        twoSuiteWorld
            values
            [ (Nothing, SuiteAct [killed, notActivated] (Just (ExitedWith 0)))
            , (Just killed, SuiteAct [killed] (Just (ExitedWith 1)))
            , (Just notActivated, SuiteAct [notActivated] (Just (ExitedWith 0)))
            ]
            [ (Nothing, SuiteAct [killed, survived, notActivated] (Just (ExitedWith 0)))
            , (Just killed, SuiteAct [killed] (Just (ExitedWith 1)))
            , (Just survived, SuiteAct [survived] (Just (ExitedWith 0)))
            , (Just notActivated, SuiteAct [] (Just (ExitedWith 0)))
            ]
    _ -> twoSuiteWorld values [] []

{- | A name that no suite has as its id ends the run with the status 64 after cabal's dry run, which builds nothing.
A known name beside it changes nothing, and a suite's name without its package is unknown too.
-}
unknownSuite :: Assertion
unknownSuite = do
    values <- either assertFailure pure fixture
    let refused :: [String] -> IO ([Text], Int, [[String]])
        refused options = do
            (outcome, world) <- campaign (twoSuiteScenario values) (arguments <> options)
            pure (fst (outcomeExit outcome), exitStatusCode (snd (outcomeExit outcome)), [take 3 run | RanCabal run _ _ <- worldLog world])
    results <- traverse refused [["--suite=layout-test"], ["--suite", "layout:test:layout-test", "--suite", "layout:test:a\nb"]]
    results @?= [(["infector: unknown test suite: " <> shown <> " (the project has layout:test:layout-doctests, layout:test:layout-test)"], 64, [["test", "all:tests", "--dry-run"]]) | shown <- ["layout-test", "layout:test:a<U+000A>b"]]

{- | A campaign of each suite alone, whose report names no other suite.
The survived mutant is not-reached in a campaign of the first suite, since only the second suite reaches it.
-}
selectedSuite :: Assertion
selectedSuite = do
    values <- either assertFailure pure fixture
    let selections :: [(Text, FilePath, [MutantStatus], [[(Text, MutantStatus)]])]
        selections =
            [ (suiteId, suiteExecutable, [Killed, Survived, NotReached, NotActivated], [[(suiteId, Killed)], [(suiteId, Survived)], [], [(suiteId, NotActivated)]])
            , (doctestsId, doctestsExecutable, [Killed, NotReached, NotReached, Survived], [[(doctestsId, Killed)], [], [], [(doctestsId, Survived)]])
            ]
    for_ selections $ \(suite, executable, statuses, runs) -> do
        (_, world) <- campaign (twoSuiteScenario values) (arguments <> ["--suite", Text.unpack suite])
        [suiteOf (viewExecutable view) | RanSuite view _ _ <- worldLog world] @?= replicate (2 + length (concat runs)) suite
        reportOf world @?= Just (RegularFile (reportWithAnnotations values (ReportAnnotations Map.empty Map.empty Map.empty) BaselinePassed Nothing statuses [(suite, executable)] runs))

-- | The id of the suite with this executable in the project of two suites.
suiteOf :: FilePath -> Text
suiteOf executable = if executable == cabalSpelling root doctestsExecutable then doctestsId else suiteId

{- | The cabal runs, the suite runs, and the lines written while the campaign ran, in their order.
A suite run shows its suite's id and its active mutant, and a baseline run shows only its suite's id.
-}
progressLog :: World -> [Text]
progressLog world = concatMap shown (reverse (worldLog world))
  where
    shown :: Event -> [Text]
    shown event = case event of
        RanCabal{} -> ["cabal"]
        RanSuite view _ _ -> [Text.unwords (("run " <> suiteOf (viewExecutable view)) : [Text.pack active | Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]])]
        WroteProgress written -> written
        _ -> []

{- | The default project with clock readings, whose baselines take 4 and 2 seconds.
Each measured mutant reads the clock before and after its run and at its decision, and its time runs from the first reading to the last.
Their times are thus 0.25, 1.04, and 15.05 seconds in the ascending order of their ids.
-}
measuredProgress :: Assertion
measuredProgress = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    let readings :: [Integer]
        readings = map (* 1000000000) [40, 44, 80, 82] <> [100000000000, 100200000000, 100250000000, 200000000000, 201000000000, 201040000000, 300000000000, 311000000000, 315050000000]
        measured :: [(MutantId, Text, Text)]
        measured = sortOn (\(mutant, _, _) -> mutant) [(killed, "killed", "3"), (survived, "survived", "5"), (notActivated, "not-activated", "9")]
    (outcome, world) <- campaign (layoutWorld values){worldClock = readings} arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    worldClock world @?= []
    progressLog world
        @?= [ "cabal"
            , "infector: checking the build's mutants"
            , "infector: running 1 suite twice without a mutation"
            , "run layout:test:layout-test"
            , "run layout:test:layout-test"
            , "infector: baseline layout:test:layout-test 4.0 s, deadline 12.0 s"
            , "infector: 4 mutants selected: 3 to measure, 1 not-reached"
            ]
            <> concat
                [ ["run layout:test:layout-test " <> renderMutantId mutant, "infector: [" <> position <> "/3] " <> status <> " src/Layout.hs:" <> line <> ":9 " <> renderMutantId mutant <> " " <> time]
                | (position, (mutant, status, line), time) <- zip3 ["1", "2", "3"] measured ["0.3 s", "1.0 s", "15.1 s"]
                ]

-- | A run takes two seconds even when another run advanced the clock before it started.
parallelProgress :: Assertion
parallelProgress = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    let durations :: Map.Map String Integer
        durations = Map.fromList [(digits mutant, 2000000000) | mutant <- [killed, survived, notActivated]]
    (_, world) <- campaign (layoutWorld values){worldDurations = durations} (arguments <> ["--jobs=2"])
    [Text.takeEnd 6 line | line <- progressLog world, "infector: [" `Text.isPrefixOf` line] @?= replicate 3 " 2.0 s"

{- | The project of two suites, whose first suite's baselines take 1 and 1.5 seconds and whose second suite's take 2 and 1 seconds.
The mutants' clock readings fall back to the length of the log, so each mutant's time rounds to zero.
-}
twoSuiteProgress :: Assertion
twoSuiteProgress = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    let readings :: [Integer]
        readings = [10000000000, 11000000000, 20000000000, 22000000000, 30000000000, 31500000000, 40000000000, 41000000000]
        measured :: [(MutantId, [Text], Text, Text)]
        measured = sortOn (\(mutant, _, _, _) -> mutant) [(killed, [doctestsId], "killed", "3"), (survived, [suiteId], "survived", "5"), (notActivated, [doctestsId, suiteId], "not-activated", "9")]
    (outcome, world) <- campaign (twoSuiteScenario values){worldClock = readings} arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    progressLog world
        @?= [ "cabal"
            , "infector: checking the build's mutants"
            , "infector: running 2 suites twice without a mutation"
            , "run layout:test:layout-doctests"
            , "run layout:test:layout-test"
            , "run layout:test:layout-doctests"
            , "run layout:test:layout-test"
            , "infector: baseline layout:test:layout-doctests 1.5 s, deadline 5.0 s"
            , "infector: baseline layout:test:layout-test 2.0 s, deadline 6.0 s"
            , "infector: 4 mutants selected: 3 to measure, 1 not-reached"
            ]
            <> concat
                [ ["run " <> suite <> " " <> renderMutantId mutant | suite <- suites]
                    <> ["infector: [" <> position <> "/3] " <> status <> " src/Layout.hs:" <> line <> ":9 " <> renderMutantId mutant <> " 0.0 s"]
                | (position, (mutant, suites, status, line)) <- zip ["1", "2", "3"] measured
                ]

-- | A campaign without a selected mutant runs no baseline, so it writes no line after the first.
progressWithoutSuites :: Assertion
progressWithoutSuites = do
    values <- either assertFailure pure fixture
    let world = withOutput "build/layout-0/build/Layout.infector.json" (Just (RegularFile (encodeManifest (manifestOf values (fixtureLayout values) "Layout" layoutSource [])))) (layoutWorld values)
    (outcome, after) <- campaign world arguments
    fst (outcomeExit outcome) @?= ["infector: 0 mutants selected"]
    progressLog after @?= ["cabal", "infector: checking the build's mutants"]

-- | A baseline that fails ends the run after the phase lines and before any suite's line.
progressBeforeFailedBaseline :: Assertion
progressBeforeFailedBaseline = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 1)))] (layoutWorld values)) arguments
    case outcome of
        CampaignStopped (BaselineFailedIn suite (ExitedWith 1) _ _) -> suite @?= suiteId
        _ -> assertFailure (show outcome)
    progressLog world @?= ["cabal", "infector: checking the build's mutants", "infector: running 1 suite twice without a mutation", "run layout:test:layout-test"]

{- | The default project, where each baseline writes half of the output cap to each of its two files.
One byte more in either baseline adds one line to the lines of a campaign whose suite writes nothing, and the outcome stays the same.
-}
baselineBeyondCap :: Assertion
baselineBeyondCap = do
    values <- either assertFailure pure fixture
    (outcome, silent) <- campaign (layoutWorld values) arguments
    let half = outputLimitBytes `div` 2
        written :: FilePath -> Integer -> [(FilePath, Integer)]
        written directory extra = let BaselineOutputPaths output errors = baselineOutputPaths directory 1 in [(output, half), (errors, half + extra)]
        beyond :: Text
        beyond = "infector: baseline layout:test:layout-test wrote 67108865 bytes, beyond the output cap of 67108864 bytes, so its later runs can end as output-limit"
    for_ [(0, 0, False), (0, 1, True), (1, 0, True)] $ \(first, second, named) -> do
        let world = (layoutWorld values){worldOutputBytes = Map.fromList (written (runDirectoryOf values) first <> written (runDirectoryOf values </> "repeat") second)}
        (flooded, after) <- campaign world arguments
        (flooded, progressLog after) @?= (outcome, [shown | line <- progressLog silent, shown <- line : [beyond | named, "infector: baseline" `Text.isPrefixOf` line]])

{- | The project of two suites, whose second suite passes the output cap in a baseline of each of two campaigns and in its first probe for interference.
The second campaign takes every mutant's result from the journal.
-}
floodingSuite :: Assertion
floodingSuite = do
    values <- either assertFailure pure fixture
    laterRun <- maybe (assertFailure "16 bytes make no salt") (pure . runDirectory root . runIdOf) (saltFromBytes (ByteString.pack [17 .. 32]))
    let flooded = [baselineOutputPaths (runDirectoryOf values) 2, baselineOutputPaths (runDirectoryOf values </> "concurrent") 3, baselineOutputPaths laterRun 2]
        world = (twoSuiteScenario values){worldOutputBytes = Map.fromList [(output, outputLimitBytes + 1) | BaselineOutputPaths output _ <- flooded]}
        afterBaselines :: World -> [Text]
        afterBaselines after = drop 2 [line | line <- progressLog after, "infector: " `Text.isPrefixOf` line, not ("infector: [" `Text.isPrefixOf` line)]
        shared :: [Text]
        shared =
            [ "infector: baseline layout:test:layout-doctests 0.0 s, deadline 5.0 s"
            , "infector: baseline layout:test:layout-test 0.0 s, deadline 5.0 s"
            , "infector: baseline layout:test:layout-test wrote 67108865 bytes, beyond the output cap of 67108864 bytes, so its later runs can end as output-limit"
            , "infector: 4 mutants selected: 3 to measure, 1 not-reached"
            ]
    (_, first) <- campaign world (arguments <> ["--jobs=2"])
    afterBaselines first @?= shared <> ["infector: checking 2 suites for interference with up to 2 runs at once", "infector: running layout:test:layout-test alone after a failed interference check"]
    (_, second) <- campaign (nextCampaign 17 first) arguments
    mutantRuns second @?= []
    afterBaselines second @?= shared <> ["infector: the journal decides 3 of the 3 mutants to measure"]

usageErrors :: Assertion
usageErrors = do
    values <- either assertFailure pure fixture
    results <- traverse (\(campaignArguments, _) -> campaign (layoutWorld values) campaignArguments) cases
    [(outcome, worldLog world) | (outcome, world) <- results] @?= [(UsageFailed failure, []) | (_, failure) <- cases]
  where
    complete :: [String]
    complete = ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace"]

    cases :: [([String], UsageError)]
    cases =
        [ ([], NoCommand)
        , (["check"], UnknownCommand "check")
        , (complete <> ["--verbose"], UnknownOption "--verbose")
        , (complete <> ["--jobs", "0"], InvalidJobs "0")
        , (complete <> ["--jobs", "1", "--jobs=2"], RepeatedOption "--jobs")
        , (complete <> ["--min-score", "100.0000000000000000001"], InvalidMinimumScore "100.0000000000000000001")
        , (complete <> ["--min-score", "--help"], InvalidMinimumScore "--help")
        , (complete <> ["--min-score=50%"], InvalidMinimumScore "50%")
        , (complete <> ["--min-score", "50", "--min-score=50"], RepeatedOption "--min-score")
        , (complete <> ["--min-score"], MissingValue "--min-score")
        , (["run", "--plugin-package-db", "/work/db", "--plugin-unit-id"], MissingValue "--plugin-unit-id")
        , (["run", "--plugin-package-db", "", "--plugin-unit-id", "x"], EmptyValue "--plugin-package-db")
        , (["run", "--plugin-unit-id", "x"], MissingOption "--plugin-package-db")
        , (complete <> ["--plugin-unit-id", "y"], RepeatedOption "--plugin-unit-id")
        , (complete <> ["--report", "html=/work/r.html"], UnknownReportFormat "html=/work/r.html")
        , (complete <> ["--report", "json"], ReportWithoutPath "json")
        , (complete <> ["extra"], UnexpectedArgument "extra")
        , (["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "x\xDCFF"], UnitIdNotUnicode)
        ]

-- | The first line, the status's number, and the requests of a campaign of the default project with these further options.
refusedWith :: [String] -> IO ([Text], Int, [Event])
refusedWith options = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) (arguments <> options)
    pure (take 1 (fst (outcomeExit outcome)), exitStatusCode (snd (outcomeExit outcome)), worldLog world)

{- | A factor that's no unsigned decimal number of at least 1 ends the run before any request, and so does a second factor.
The line names the value as inert text.
-}
timeoutFactorErrors :: Assertion
timeoutFactorErrors = do
    let malformed :: [(String, Text)]
        malformed = [(value, Text.pack value) | value <- ["0", "0.999999", "00.9", "-3", "+3", "3.", ".5", "1.5.0", "3e0", "0x3", " 3", "3 ", "\xFF13", "NaN", "--help"]] <> [("3\n", "3<U+000A>")]
    results <- traverse (\(value, _) -> refusedWith ["--timeout-factor", value]) malformed
    results @?= [(["infector: expected a decimal number of at least 1 for --timeout-factor: " <> shown], 64, []) | (_, shown) <- malformed]
    repeated <- refusedWith ["--timeout-factor=2", "--timeout-factor", "2"]
    repeated @?= (["infector: repeated option: --timeout-factor"], 64, [])

{- | A floor that's no unsigned decimal number of seconds with at most six fractional digits ends the run before any request.
A second floor does too, and the line names the value as inert text.
-}
timeoutFloorErrors :: Assertion
timeoutFloorErrors = do
    let malformed :: [(String, Text)]
        malformed = [(value, Text.pack value) | value <- ["-5", "+5", "5.", ".5", "5s", "5.0000000", "0.0000001", "1.5.0", "5e0", "0x5", " 5", "5 ", "\xFF15", "Infinity", "--help"]] <> [("5\n", "5<U+000A>")]
    results <- traverse (\(value, _) -> refusedWith ["--timeout-floor", value]) malformed
    results @?= [(["infector: expected an unsigned decimal number of seconds with at most 6 fractional digits for --timeout-floor: " <> shown], 64, []) | (_, shown) <- malformed]
    repeated <- refusedWith ["--timeout-floor=5", "--timeout-floor", "5"]
    repeated @?= (["infector: repeated option: --timeout-floor"], 64, [])

projectShape :: Assertion
projectShape = do
    values <- either assertFailure pure fixture
    let description = root </> "layout.cabal"
        broken = "cabal-version: 3.0\nname layout\n" :: ByteString.ByteString
        cases =
            [ (withEntry description Nothing, MissingPackageDescription)
            , (withEntry (root </> "other.cabal") (Just (RegularFile (descriptionWith ["layout-test"]))), AmbiguousPackageDescriptions ["layout.cabal", "other.cabal"])
            , (withEntry (root </> ".cabal") (Just (RegularFile (descriptionWith ["layout-test"]))) . withEntry description Nothing, MissingPackageDescription)
            , (withEntry description (Just (RegularFile (descriptionWith []))), PackageWithoutTestSuite description)
            , (withEntry description (Just Unreadable), UnreadableFile description)
            , (withEntry description (Just (RegularFile broken)), fromLeft MissingPackageDescription (packageShape description broken))
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    [(outcome, changedNothing world) | (outcome, world) <- results] @?= [(stopped failure, True) | (_, failure) <- cases]

cabalFailures :: Assertion
cabalFailures = do
    values <- either assertFailure pure fixture
    let cases =
            [ (withCabal (\cabal -> cabal{cabalEnding = Just (ExitedWith 1)}), BuildFailedWithStatus 1)
            , (withCabal (\cabal -> cabal{cabalEnding = Just (KilledBy 9)}), CabalKilledBy 9)
            , (withCabal (\cabal -> cabal{cabalEnding = Nothing}), CabalDidNotStart)
            , (withCabal (\cabal -> cabal{cabalRemoved = Just "INFECTOR_CAPTURE_SALT"}), CaptureFailed ["missing-salt"])
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

-- | The model world's cabal reports GHC 9.8.4 with cabal-install 3.18.2.0, which only an explicit plugin can serve.
unservedToolchain :: Assertion
unservedToolchain = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) ["run", "--report", "json=/work/report.json"]
    (outcomeExit outcome, ranCabal world)
        @?= ( (["infector: can't load the compiler plugin: the bundled plugin requires GHC 9.10, 9.12, or 9.14 with cabal-install 3.16 (3.16.1.0 or later) or 3.18, but the campaign found ghc-9.8.4 with cabal-install 3.18.2.0"], BuildFailed)
            , False
            )

captureFailures :: Assertion
captureFailures = do
    values <- either assertFailure pure fixture
    otherSalt <- maybe (assertFailure "16 bytes make no salt") pure (saltFromBytes (ByteString.pack [101 .. 116]))
    let captures = runDirectoryOf values </> "captures"
        name = captureName suiteExecutable <> ".json"
        foreignEnvironment = fromRight Map.empty (cabalEnvironment ':' otherSalt captures (snapshotOf (worldEnvironment (layoutWorld values))))
    staleBytes <- case decideCapture ':' (Map.toList foreignEnvironment) [suiteExecutable] root of
        WriteCapture _ bytes -> pure bytes
        other -> assertFailure ("expected a capture of another campaign, but got " <> show other)
    let cases =
            [ (withCabal (\cabal -> cabal{cabalSuites = []}), SuiteWithoutCapture suiteId)
            , (withCabal (\cabal -> cabal{cabalSuites = [], cabalCaptureExtras = [(name, RegularFile staleBytes)]}), UnresolvableCapture (captures </> name) StaleCapture)
            , (withCabal (\cabal -> cabal{cabalCaptureExtras = [("notes.txt", RegularFile "")]}), UnexpectedCaptureEntry "notes.txt")
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

{- | Two captures of the suite's one file, the second spelled from @/work@ through another @/./@, end as duplicates under the canonical path.
A capture of another executable that no suite's @bin-file@ names ends as a capture without a suite.
-}
spelledCaptureFailures :: Assertion
spelledCaptureFailures = do
    values <- either assertFailure pure fixture
    let captures = runDirectoryOf values </> "captures"
        other = root </> "dist-infector/build/other/other"
        nameOf :: FilePath -> FilePath -> FilePath
        nameOf package executable = captures </> captureName (cabalSpelling package executable) <> ".json"
        cases =
            [ (withCabal (\cabal -> cabal{cabalSuites = cabalSuites cabal <> [(suiteExecutable, suiteArguments, "/work")]}), DuplicateCaptures suiteExecutable (sort [nameOf root suiteExecutable, nameOf "/work" suiteExecutable]))
            , (withOutput "build/other/other" (Just (RegularFile "other executable\n")) . withCabal (\cabal -> cabal{cabalSuites = cabalSuites cabal <> [(other, [], root)]}), CaptureWithoutSuite (nameOf root other))
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

manifestFailures :: Assertion
manifestFailures = do
    values <- either assertFailure pure fixture
    let otherPath = "build/layout-0/build/Other.infector.json" :: FilePath
        layoutPath = "build/layout-0/build/Layout.infector.json" :: FilePath
        otherManifest = manifestOf values (fixtureOther values) "Other" otherSource []
        layoutManifest = manifestOf values (fixtureLayout values) "Layout" layoutSource (map fst (fixtureRecords values))
        cases =
            [ (withOutput otherPath Nothing, MissingManifests ((fixtureOther values, []) :| []) [])
            , (withOutput otherPath (Just (RegularFile (encodeManifest otherManifest{manifestSession = sessionDigest "another session"}))), MissingManifests ((fixtureOther values, [root </> "dist-infector" </> otherPath]) :| []) [])
            , (withOutput layoutPath (Just (RegularFile (encodeManifest layoutManifest{manifestOutcome = InternalError "panic"}))), ModuleInternalError (fixtureLayout values) "panic")
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

runFailures :: Assertion
runFailures = do
    values <- either assertFailure pure fixture
    (killed, _, _, _) <- mutantIds values
    let BaselineOutputPaths standardOutput standardError = baselineOutputPaths (runDirectoryOf values) 1
        baselineActs = [(Nothing, SuiteAct (map digits (fixtureIds values)) (Just (ExitedWith 0)))] :: [(Maybe String, SuiteAct)]
        cases =
            [ (withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 1)))], BaselineFailedIn suiteId (ExitedWith 1) standardOutput standardError)
            , (withActs suiteExecutable [(Nothing, SuiteAct ["fedcba9876543210"] (Just (ExitedWith 0)))], UnknownTracedMutant suiteId "fedcba9876543210")
            ,
                ( withActs suiteExecutable (baselineActs <> [(Just (digits mutant), SuiteAct (if mutant == killed then [digits mutant, "zz"] else []) (Just (ExitedWith 1))) | mutant <- fixtureIds values])
                , ForeignTracedName killed suiteId "zz"
                )
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

unwritableReport :: Assertion
unwritableReport = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign ((layoutWorld values){worldUnwritable = Set.singleton "/work/report.json"}) arguments
    outcome @?= stopped (UnwritableFile "/work/report.json")
    length [() | RanSuite{} <- worldLog world] @?= 5

{- | Two report targets, of which the first, the second, or both can't take the report.
The program writes to every target in the order of the command line, also after a write that failed.
The failure names the first target that failed, and each writable target holds the report's bytes.
-}
everyReportTarget :: Assertion
everyReportTarget = do
    values <- either assertFailure pure fixture
    let targets = ["/work/report.json", "/work/other.json"] :: [FilePath]
        report = RegularFile (expectedReport values)
        cases =
            [ (["/work/report.json"], UnwritableFile "/work/report.json")
            , (["/work/other.json"], UnwritableFile "/work/other.json")
            , (targets, UnwritableFile "/work/report.json")
            ]
    results <- traverse (\(unwritable, _) -> campaign ((layoutWorld values){worldUnwritable = Set.fromList unwritable}) (reportingTo targets)) cases
    [(outcome, [(path, worked) | Wrote path _ worked <- reverse (worldLog world), path `elem` targets], [Map.lookup target (worldEntries world) == Just report | target <- targets]) | (outcome, world) <- results]
        @?= [ (stopped failure, [(target, target `notElem` unwritable) | target <- targets], [target `notElem` unwritable | target <- targets])
            | (unwritable, failure) <- cases
            ]

{- | Two report targets that are one path after the join with the root give one write.
Two paths of one file through a symbolic link stay two writes of the same bytes.
-}
samePathTargets :: Assertion
samePathTargets = do
    values <- either assertFailure pure fixture
    let report = expectedReport values
        linked = "/work/linked/report.json" :: FilePath
    (_, joined) <- campaign (layoutWorld values) (reportingTo ["report.json", root </> "report.json"])
    [path | Wrote path _ _ <- worldLog joined, path == root </> "report.json"] @?= [root </> "report.json"]
    (_, twice) <- campaign (withEntry "/work/linked" (Just (SymbolicLink "/work")) (layoutWorld values)) (reportingTo ["/work/report.json", linked])
    [(path, bytes) | Wrote path bytes _ <- reverse (worldLog twice), path `elem` ["/work/report.json", linked]] @?= [("/work/report.json", report), (linked, report)]

{- | A report target beside the temporary file that an earlier write left, once a regular file and once a link to a file elsewhere.
The write removes the temporary file, leaves the link's target alone, and gives the report its bytes.
-}
staleReportTemporary :: Assertion
staleReportTemporary = do
    values <- either assertFailure pure fixture
    let stale = temporaryPath "/work/report.json"
        elsewhere = "/work/elsewhere" :: FilePath
    afters <- traverse (\entry -> snd <$> campaign (withEntry elsewhere (Just (RegularFile "elsewhere")) (withEntry stale (Just entry) (layoutWorld values))) arguments) [RegularFile "{\"format\"", SymbolicLink elsewhere]
    [(reportOf after, Map.lookup stale (worldEntries after), Map.lookup elsewhere (worldEntries after)) | after <- afters]
        @?= replicate 2 (Just (RegularFile (expectedReport values)), Nothing, Just (RegularFile "elsewhere"))

-- | The default command line with these report targets in place of its own.
reportingTo :: [FilePath] -> [String]
reportingTo targets = take 5 arguments <> concat [["--report", "json=" <> target] | target <- targets]

-- | A report path that names an existing directory, which the write leaves unchanged.
reportOntoDirectory :: Assertion
reportOntoDirectory = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (withEntry "/work/report.json" (Just Directory) (layoutWorld values)) arguments
    (outcome, Map.lookup "/work/report.json" (worldEntries world)) @?= (stopped (UnwritableFile "/work/report.json"), Just Directory)

{- | A report destination below a directory that the world doesn't hold, in a world without random bytes.
The world refuses the destination as the interpreter does.
The program asks for it before the salt's random bytes, which come before the compiler, the plugin, and cabal's test command.
-}
missingReportDirectory :: Assertion
missingReportDirectory = do
    values <- either assertFailure pure fixture
    let refusal = fst <$> interpret (layoutWorld values){worldRandom = []} (runCampaign ':' (reportingTo ["/work/missing/report.json"]))
    refusal @?= Left "the program tried to resolve a report destination in /work/missing, which isn't a directory"

{- | A report destination directly in the build directory, in a world that doesn't hold that directory yet.
The program makes the build directory before it asks for the destination, so the campaign completes and writes the report there.
-}
reportIntoBuildDirectory :: Assertion
reportIntoBuildDirectory = do
    values <- either assertFailure pure fixture
    let destination = root </> "dist-infector" </> "report.json"
        written = Map.lookup destination . worldEntries . snd <$> interpret (layoutWorld values) (runCampaign ':' (reportingTo [destination]))
    written @?= Right (Just (RegularFile (expectedReport values)))

{- | Both formats at one file outside the build directory, beside a destination directly in that directory, in a world without it.
The destinations outside the build directory decide the usage error, so the program ends before it makes that directory.
-}
conflictOutsideBuildDirectory :: Assertion
conflictOutsideBuildDirectory = do
    values <- either assertFailure pure fixture
    let build = root </> "dist-infector"
        reports = ["--report", "json=/work/out.json", "--report", "stryker=/work/out.json", "--report", "json=" <> build </> "x.json"]
    (outcome, world) <- campaign (layoutWorld values) (take 5 arguments <> reports)
    (outcome, Map.lookup build (worldEntries world)) @?= (UsageFailed (ConflictingReportDestination "/work/out.json"), Nothing)

{- | A native destination directly in an existing build directory, which is a symbolic link to the file that a Stryker destination names through @..@.
The spelling places the Stryker destination outside the build directory, so the program asks for the two in different steps.
The usage error thus shows that the program asks for a destination directly in the build directory and compares the canonical paths of all of them.
-}
conflictAcrossBuildDirectory :: Assertion
conflictAcrossBuildDirectory = do
    values <- either assertFailure pure fixture
    let build = root </> "dist-infector"
        world = withEntry (build </> "a.json") (Just (SymbolicLink (build </> "b.json"))) (withEntry build (Just Directory) (layoutWorld values))
    (outcome, _) <- campaign world (take 5 arguments <> ["--report", "json=dist-infector/a.json", "--report", "stryker=src/../dist-infector/b.json"])
    outcome @?= UsageFailed (ConflictingReportDestination (build </> "b.json"))

{- | A root whose package description is a symbolic link to a file elsewhere, beside a directory named like a package description.
The request for the root's regular files follows the link, as cabal does, and never lists the directory.
-}
rootEntries :: Assertion
rootEntries = do
    values <- either assertFailure pure fixture
    let world =
            withEntry (root </> "old.cabal") (Just Directory)
                . withEntry (root </> "layout.cabal") (Just (SymbolicLink "/work/shared/layout.cabal"))
                . withEntry "/work/shared/layout.cabal" (Just (RegularFile (descriptionWith ["layout-test"])))
                . withEntry "/work/shared" (Just Directory)
                $ layoutWorld values
    (outcome, _) <- campaign world arguments
    snd (outcomeExit outcome) @?= UndetectedMutants

{- | A world that already holds the directory of the run that its random bytes give.
The run's directory must be new, which makes everything below it new by construction.
-}
existingRunDirectory :: Assertion
existingRunDirectory = do
    values <- either assertFailure pure fixture
    let runs = runsDirectory root
        world = foldr (\path -> withEntry path (Just Directory)) (layoutWorld values) [root </> "dist-infector", root </> "dist-infector/infector", runs, runDirectoryOf values]
    (outcome, after) <- campaign world arguments
    (outcome, ranCabal after) @?= (stopped (RunDirectoryExists (runDirectoryOf values)), False)

{- | A mutable source, a capture, a failure marker, and the plan whose bytes the interpreter can't read, and a mutable source whose link leads to such a file.
Each gives the unreadable-file failure with its path, so a file that vanished never looks like a module that the plugin skipped.
A directory with a capture's name is one such capture.
The marker's path ends in @.failure@, which marks the file as a failure marker, and the linked source's path is its canonical path.
-}
unreadableFiles :: Assertion
unreadableFiles = do
    values <- either assertFailure pure fixture
    let captures = runDirectoryOf values </> "captures"
        strayCapture = captureName "/work/elsewhere/suite" <> ".json"
        strayMarker = captureName "/work/elsewhere/suite" <> ".failure"
        linkedSource = "/work/elsewhere/Other.hs" :: FilePath
    rootPath <- maybe (assertFailure "expected an absolute root") pure (parseAbsolutePath (Text.pack root))
    sourcePaths <- traverse (maybe (assertFailure "expected an absolute source") pure . parseAbsolutePath . Text.pack) [root </> "src/Layout.hs", linkedSource]
    -- Cabal starts with the session of the linked source's canonical path, which the program reads only after the build.
    linkedSession <- either (assertFailure . show) (pure . encodeSession) (session rootPath (Set.fromList sourcePaths))
    let cases =
            [ (withEntry (root </> "src/Other.hs") (Just Unreadable), UnreadableFile (root </> "src/Other.hs"))
            , (withCabal (\cabal -> cabal{cabalCaptureExtras = [(strayCapture, Directory)]}), UnreadableFile (captures </> strayCapture))
            , (withCabal (\cabal -> cabal{cabalCaptureExtras = [(strayMarker, Unreadable)]}), UnreadableFile (captures </> strayMarker))
            , (withOutput "cache/plan.json" (Just Unreadable), UnreadableFile (root </> "dist-infector/cache/plan.json"))
            , (withCabal (\cabal -> cabal{cabalSession = linkedSession}) . withEntry (root </> "src/Other.hs") (Just (SymbolicLink linkedSource)) . withEntry linkedSource (Just Unreadable), UnreadableFile linkedSource)
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

-- | The only manifest of @src/Other.hs@ is a file that the interpreter can't read, so the file lacks a current manifest, and that manifest is the hint.
unreadableManifest :: Assertion
unreadableManifest = do
    values <- either assertFailure pure fixture
    (outcome, _) <- campaign (withOutput "build/layout-0/build/Other.infector.json" (Just Unreadable) (layoutWorld values)) arguments
    outcome @?= stopped (MissingManifests ((fixtureOther values, []) :| []) [root </> "dist-infector/build/layout-0/build/Other.infector.json"])

-- | The manifest of @src/Other.hs@ below the build directory is a symbolic link to a current manifest elsewhere, which the walk below the build directory never follows.
linkedManifest :: Assertion
linkedManifest = do
    values <- either assertFailure pure fixture
    let elsewhere = "/work/elsewhere/Other.infector.json" :: FilePath
        world =
            withOutput "build/layout-0/build/Other.infector.json" (Just (SymbolicLink elsewhere))
                . withEntry elsewhere (Just (RegularFile (encodeManifest (manifestOf values (fixtureOther values) "Other" otherSource []))))
                . withEntry "/work/elsewhere" (Just Directory)
                $ layoutWorld values
    (outcome, _) <- campaign world arguments
    outcome @?= stopped (MissingManifests ((fixtureOther values, []) :| []) [])

{- | A suite whose working directory doesn't exist, and a baseline whose standard output the interpreter can't create.
Each run is one that didn't start, which ends the campaign with the status 5, the suite, and its executable.
-}
failuresBeforeTheProcess :: Assertion
failuresBeforeTheProcess = do
    values <- either assertFailure pure fixture
    (_, full) <- campaign (layoutWorld values) arguments
    baselineOutput <- case [standardOutput | RanSuite _ standardOutput _ <- reverse (worldLog full)] of
        output : _ -> pure output
        [] -> assertFailure "expected a baseline run"
    let cases =
            [ withCabal (\cabal -> cabal{cabalSuites = [(executable, options, root </> "gone") | (executable, options, _) <- cabalSuites cabal]})
            , \world -> world{worldUnwritable = Set.singleton baselineOutput}
            ]
    results <- traverse (\change -> campaign (change (layoutWorld values)) arguments) cases
    -- Cabal spells the executable from the package's directory, so the missing package directory leaves the plain spelling.
    map fst results @?= [stopped (SuiteDidNotStart suiteId executable) | executable <- [cabalSpelling (root </> "gone") suiteExecutable, cabalSpelling root suiteExecutable]]

-- | A baseline that didn't start, and a run of the survived mutant that didn't start.
suitesThatDidNotStart :: Assertion
suitesThatDidNotStart = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let notStarted = [(active, if active == Just (digits survived) then SuiteAct [] Nothing else act) | (active, act) <- actsOf values]
        cases = [withActs suiteExecutable [(Nothing, SuiteAct [] Nothing)], withActs suiteExecutable notStarted]
    results <- traverse (\change -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= replicate 2 (stopped (SuiteDidNotStart suiteId (cabalSpelling root suiteExecutable)))

-- | A @.gitignore@ and a session file that the interpreter can't write, each named in its failure before cabal starts.
unwritableWorkspace :: Assertion
unwritableWorkspace = do
    values <- either assertFailure pure fixture
    let paths = [root </> "dist-infector/.gitignore", sessionFile values]
    results <- traverse (\path -> campaign ((layoutWorld values){worldUnwritable = Set.singleton path}) arguments) paths
    [(outcome, ranCabal world) | (outcome, world) <- results] @?= [(stopped (UnwritableFile path), False) | path <- paths]

-- | The executable outside the test build has no source in the session.
mixedPackagePlan :: Assertion
mixedPackagePlan = do
    values <- either assertFailure pure fixture
    let description = descriptionWith ["layout-test"] <> "executable print-layout\n  main-is: Print.hs\n  build-depends: base\n  default-language: Haskell2010\n"
        world = withEntry (root </> "layout.cabal") (Just (RegularFile description)) (layoutWorld values)
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    [take 3 run | RanCabal run _ _ <- worldLog after, "--dry-run" `elem` run] @?= [["test", "all:tests", "--dry-run"]]
    let mixed = withOutput "cache/plan.json" (Just (RegularFile mixedLibraryPlan)) world
    (_, together) <- campaign mixed arguments
    [identifier | RefreshedLibrary _ _ identifier _ <- worldLog together] @?= [UnitId "layout-0-inplace"]

{- | A package whose one library is the internal library @helper@, which makes the campaign build the suites before it captures them.
The wrapper flag belongs to each unit's configuration, so the build run carries the test run's flag, and cabal configures each unit once.
The plan can also include a public library in a second package.
The campaign completes with the report of the default project.
-}
internalLibraryRuns :: [Text] -> Assertion
internalLibraryRuns dependencies = do
    values <- either assertFailure pure fixture
    let description =
            encodeUtf8 . Text.unlines $
                [ "cabal-version: 3.0"
                , "name: layout"
                , "version: 0"
                , "library helper"
                , "  exposed-modules: Layout Other"
                , "  hs-source-dirs: src"
                , "  build-depends: base"
                , "  default-language: Haskell2010"
                , "test-suite layout-test"
                , "  type: exitcode-stdio-1.0"
                , "  main-is: Main.hs"
                , "  hs-source-dirs: test"
                , "  build-depends: " <> Text.intercalate ", " ("base" : "helper" : dependencies)
                , "  default-language: Haskell2010"
                ]
        support = root </> "support"
        supportPackage :: ByteString.ByteString
        supportPackage = "cabal-version: 3.0\nname: support\nversion: 0\nlibrary\n  exposed-modules: Support\n  default-language: Haskell2010\n"
        base = case dependencies of
            [] -> layoutWorld values
            _ ->
                withEntry support (Just Directory)
                    . withEntry (support </> "support.cabal") (Just (RegularFile supportPackage))
                    . withEntry (support </> "Support.hs") (Just (RegularFile "module Support where\n"))
                    $ layoutWorld values
        world =
            withOutput "cache/plan.json" (Just (RegularFile (internalLibraryPlan dependencies)))
                . withEntry (root </> "layout.cabal") (Just (RegularFile description))
                $ base
        wrapper :: String
        wrapper = "--test-wrapper=/work/bin/infector"
    (outcome, after) <- campaign world (arguments <> if null dependencies then [] else ["--mutate-package", "layout"])
    snd (outcomeExit outcome) @?= UndetectedMutants
    Map.lookup "/work/report.json" (worldEntries after) @?= Just (RegularFile (expectedReport values))
    [identifier | RefreshedLibrary _ _ identifier _ <- reverse (worldLog after)] @?= map (UnitId . (<> "-0-inplace")) ("layout" : dependencies)
    [take 2 run <> filter ("--test-wrapper=" `isPrefixOf`) run | RanCabal run _ _ <- reverse (worldLog after)]
        @?= [["test", "all:tests"], ["build", "all:tests", wrapper], ["test", "all", wrapper]]

{- | A plan that doesn't decode, a mutable source whose canonical path holds a carriage return, and an environment of infector's names alone.
The plan fails after the build, and the session and the environment fail before cabal starts.
-}
protocolFailures :: Assertion
protocolFailures = do
    values <- either assertFailure pure fixture
    let linked = root </> "src/Ot\rher.hs"
        plan = root </> "dist-infector/cache/plan.json"
    unrepresentable <- maybe (assertFailure "expected an absolute path") pure (parseAbsolutePath (Text.pack linked))
    decodeFailure <- either pure (const (assertFailure "expected a plan that doesn't decode")) (decodeBuildPlan "{")
    let world = layoutWorld values
        cases =
            [ (withOutput "cache/plan.json" (Just (RegularFile "{")) world, UndecodablePlan plan decodeFailure, False)
            , (withEntry (root </> "src/Other.hs") (Just (SymbolicLink linked)) (withEntry linked (Just (RegularFile otherSource)) world), RefusedSession (UnrepresentablePath unrepresentable), True)
            , (world{worldEnvironment = [("INFECTOR_ACTIVE", "0000000000000000")]}, EnvironmentWithoutVariables, True)
            ]
    results <- traverse (\(changed, _, _) -> campaign changed arguments) cases
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped failure, unchanged) | (_, failure, unchanged) <- cases]

{- | A root whose canonical path holds a lone surrogate, and a mutable file whose symbolic link leads to such a path.
Each fails with the path as given, and nothing converts the path lossily.
-}
pathsNotUnicode :: Assertion
pathsNotUnicode = do
    values <- either assertFailure pure fixture
    let strangeRoot = "/work/lay\xDCFFout" :: FilePath
        strangeSource = root </> "src/Ot\xDC80her.hs"
        world = layoutWorld values
        cases =
            [ (relocated strangeRoot world, PathNotUnicode strangeRoot)
            , (withEntry (root </> "src/Other.hs") (Just (SymbolicLink strangeSource)) (withEntry strangeSource (Just (RegularFile otherSource)) world), PathNotUnicode strangeSource)
            ]
    results <- traverse (\(changed, _) -> campaign changed arguments) cases
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped failure, True) | (_, failure) <- cases]

-- | The world with its project below another root, which every entry below the old root follows.
relocated :: FilePath -> World -> World
relocated newRoot world = world{worldRoot = newRoot, worldEntries = Map.mapKeys moved (worldEntries world)}
  where
    moved :: FilePath -> FilePath
    moved path
        | root `isPrefixOf` path = newRoot <> drop (length root) path
        | otherwise = path

{- | A root whose canonical path is relative, and a mutable file whose symbolic link leads to a relative path.
Each fails with the path as given before any change, and nothing makes the path absolute on its own.
-}
pathsNotAbsolute :: Assertion
pathsNotAbsolute = do
    values <- either assertFailure pure fixture
    let relativeRoot = "work/layout" :: FilePath
        relativeSource = "work/elsewhere/Other.hs" :: FilePath
        world = layoutWorld values
        cases =
            [ (relocated relativeRoot world, PathNotAbsolute relativeRoot)
            , (withEntry (root </> "src/Other.hs") (Just (SymbolicLink relativeSource)) (withEntry relativeSource (Just (RegularFile otherSource)) world), PathNotAbsolute relativeSource)
            ]
    results <- traverse (\(changed, _) -> campaign changed arguments) cases
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped failure, True) | (_, failure) <- cases]

-- | The default campaign asks for exactly 16 random bytes, and a system that answers 8 or 17 fails the campaign with that count before any change.
randomBytes :: Assertion
randomBytes = do
    values <- either assertFailure pure fixture
    (_, full) <- campaign (layoutWorld values) arguments
    [count | DrewRandom count <- worldLog full] @?= [16]
    results <- traverse (\count -> campaign ((layoutWorld values){worldRandom = [ByteString.pack [1 .. fromIntegral count]]}) arguments) counts
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped (UnusableRandomBytes count), True) | count <- counts]
  where
    counts :: [Int]
    counts = [8, 17]

-- | The world with a signal that interrupts the request that waits after this many others, before that request started.
interruptedBefore :: InterruptingSignal -> Int -> World -> World
interruptedBefore signal at world = world{worldInterruption = Just (Interruption at signal False)}

-- | The number of requests that wait before the first run of a mutant in the campaign that nothing interrupted, which ended in this world.
waitsBeforeMutantRuns :: World -> Int
waitsBeforeMutantRuns whole = worldWaits whole - length (mutantRuns whole)

-- | The requests that change the journal, the runs, or the build, or start a process, after the request that a signal interrupted.
changesAfterInterruption :: World -> [Event]
changesAfterInterruption world = filter changes (drop 1 (dropWhile (not . interruption) (reverse (worldLog world))))
  where
    interruption :: Event -> Bool
    interruption event = case event of
        InterruptedWait _ -> True
        _ -> False

    changes :: Event -> Bool
    changes event = case event of
        InterruptedWait _ -> False
        Wrote{} -> False
        WroteProgress _ -> False
        ReadBytes _ -> False
        _ -> True

-- | The two lines of a campaign that this signal interrupted among the mutant runs, with these counts and this many mutants left of this many to measure.
interruptedLines :: InterruptingSignal -> Text -> Int -> Int -> [Text]
interruptedLines signal counts left measured =
    [ "infector: " <> counts
    , "infector: interrupted by " <> signalName signal <> " with " <> Text.pack (show left) <> " of the " <> Text.pack (show measured) <> (if measured == 1 then " mutant" else " mutants") <> " to measure left, and the same command continues from the journal"
    ]

{- | The default project, interrupted before each of its requests that wait in turn.
They're the compiler's path, the plugin's library, cabal's run, the check of the two manifests, the two baselines, and the three runs of the measured mutants.
Before the first mutant run, each signal ends the campaign with its one line, and the campaign writes no report.
Among the mutant runs, the report holds the mutants that the runs before the signal decided, the not-reached one, and the others as pending.
The journal holds a record of each of those runs.
No request after the interrupted one changes anything but the report.
-}
interruptedAtEachWait :: Assertion
interruptedAtEachWait = do
    values <- either assertFailure pure fixture
    (killed, survived, notReached, notActivated) <- mutantIds values
    (_, whole) <- campaign (layoutWorld values) arguments
    results <- traverse (\at -> campaign (interruptedBefore Interrupt at (layoutWorld values)) arguments) [0 .. worldWaits whole - 1]
    [name | (_, after) <- results, InterruptedWait name <- worldLog after]
        @?= ["ReadProjectCompiler", "RegisteredPluginLibrary", "RunCabal", "InterfaceUsesManifest", "InterfaceUsesManifest", "RunSuite", "RunSuite", "RunWithDeadline", "RunWithDeadline", "RunWithDeadline"]
    concatMap (changesAfterInterruption . snd) results @?= []
    let (before, among) = splitAt (waitsBeforeMutantRuns whole) results
    [(outcome, Map.lookup "/work/report.json" (worldEntries after)) | (outcome, after) <- before] @?= replicate 7 (CampaignInterrupted Interrupt BeforeMutantRuns, Nothing)
    signals <- traverse (\signal -> fst <$> campaign (interruptedBefore signal 0 (layoutWorld values)) arguments) [minBound .. maxBound]
    map outcomeExit signals
        @?= [ (["infector: interrupted by " <> signalName signal <> " before the first mutant ran"], Interrupted signal)
            | signal <- [minBound .. maxBound]
            ]
    let measured = sortOn fst [(killed, Killed), (survived, Survived), (notActivated, NotActivated)]
        expected decided =
            [ fromMaybe (if mutant == notReached then NotReached else Pending) (lookup mutant decided)
            | mutant <- [killed, survived, notReached, notActivated]
            ]
        runsOf :: [(MutantId, MutantStatus)] -> [[(Text, MutantStatus)]]
        runsOf decided = [[(suiteId, status) | Just status <- [lookup mutant decided]] | mutant <- [killed, survived, notReached, notActivated]]
    [(outcome, Map.lookup "/work/report.json" (worldEntries after), length [() | Appended _ _ True <- worldLog after]) | (outcome, after) <- among]
        @?= [ ( CampaignInterrupted Interrupt (DuringMutantRuns ReuseJournal (summarize (expected decided)) 3)
              , Just (RegularFile (interruptedReport values Interrupt (expected decided) (runsOf decided)))
              , ran
              )
            | ran <- [0 .. 2]
            , let decided = take ran measured
            ]
    map (fst . outcomeExit . fst) (take 1 among) @?= [interruptedLines Interrupt "1 not-reached, 3 pending" 3 3]

{- | The project of two suites, where both reach the survived mutant, interrupted before the survived mutant's run in the second suite.
The mutant stays pending with the run in the first suite in its report, and the journal keeps that run's record.
The next campaign takes the record and runs the mutant only in the second suite, and ends as a campaign that nothing interrupted.
-}
partlyRunMutant :: Assertion
partlyRunMutant = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let world = twoSuiteWorld values [(Nothing, SuiteAct [digits survived] (Just (ExitedWith 0))), (Just (digits survived), SuiteAct [digits survived] (Just (ExitedWith 0)))] (actsOf values)
    (complete, whole) <- campaign world arguments
    at <- maybe (assertFailure "expected a run of the survived mutant in layout:test:layout-test") pure (lookup (suiteId, digits survived) (zip (mutantRuns whole) [waitsBeforeMutantRuns whole ..]))
    (outcome, after) <- campaign (interruptedBefore Terminate at world) arguments
    snd (outcomeExit outcome) @?= Interrupted Terminate
    [(recordMutant record, recordSuite record) | JournalEntry record <- journalOf after, recordMutant record == survived] @?= [(survived, doctestsId)]
    report <- maybe (assertFailure "expected the report") pure (Map.lookup "/work/report.json" (worldEntries after))
    case report of
        RegularFile bytes -> assertBool (show bytes) (("\"" <> encodeUtf8 (renderMutantId survived) <> "\"") `ByteString.isInfixOf` bytes && "\"status\": \"pending\"" `ByteString.isInfixOf` bytes)
        _ -> assertFailure "expected the report's bytes"
    (again, rerun) <- campaign (nextCampaign 17 after) arguments
    [run | run@(_, active) <- mutantRuns rerun, active == digits survived] @?= [(suiteId, digits survived)]
    snd (outcomeExit again) @?= snd (outcomeExit complete)
    summaryLine again @?= summaryLine complete

-- | A campaign of one requested mutant, interrupted before its run, which counts that mutant pending in the singular.
requestedMutantInterrupted :: Assertion
requestedMutantInterrupted = do
    values <- either assertFailure pure fixture
    (killed, _, _, _) <- mutantIds values
    let requested = arguments <> ["--mutant", digits killed]
    (_, whole) <- campaign (layoutWorld values) requested
    (outcome, after) <- campaign (interruptedBefore Hangup (waitsBeforeMutantRuns whole) (layoutWorld values)) requested
    outcomeExit outcome @?= (interruptedLines Hangup "1 pending" 1 1, Interrupted Hangup)
    case Map.lookup "/work/report.json" (worldEntries after) of
        Just (RegularFile bytes) -> [field `ByteString.isInfixOf` bytes | field <- ["\"format-number\": 4", "\"status\": \"pending\"", "\"pending\": 1", "\"exit-code\": 129"]] @?= replicate 4 True
        _ -> assertFailure "expected the report"
    mutantRuns after @?= []

{- | A campaign of the measured mutant with the greatest id, and then a campaign of every mutant that a signal interrupts before its first mutant run.
The journal decides that mutant, which comes after the interrupted run, so the report holds its status, and not pending.
-}
journalAfterInterruption :: Assertion
journalAfterInterruption = do
    values <- either assertFailure pure fixture
    (killed, survived, notReached, notActivated) <- mutantIds values
    let measured = sortOn fst [(killed, Killed), (survived, Survived), (notActivated, NotActivated)]
    (lastMutant, lastStatus) <- maybe (assertFailure "expected three measured mutants") pure (listToMaybe (reverse measured))
    (_, afterFirst) <- campaign (layoutWorld values) (arguments <> ["--mutant", digits lastMutant])
    (_, whole) <- campaign (nextCampaign 17 afterFirst) arguments
    (outcome, after) <- campaign (interruptedBefore Interrupt (waitsBeforeMutantRuns whole) (nextCampaign 17 afterFirst)) arguments
    let statuses = [if mutant == lastMutant then lastStatus else if mutant == notReached then NotReached else Pending | mutant <- [killed, survived, notReached, notActivated]]
    outcome @?= CampaignInterrupted Interrupt (DuringMutantRuns ReuseJournal (summarize statuses) 3)
    Map.lookup "/work/report.json" (worldEntries after)
        @?= Just (RegularFile (interruptedReport values Interrupt statuses [[(suiteId, status) | mutant == lastMutant] | (mutant, status) <- zip [killed, survived, notReached, notActivated] statuses]))

{- | A campaign with @--group-duplicates@ of the grouped project, whose suite reaches and kills the mutants of the three smallest ids.
The mutant of the second id is the duplicate of the first, so it has no run, and a signal interrupts the campaign before the run of the third.
The report holds the killed mutant, the duplicate, the pending mutant, and the not-reached one.
Each mutant that a streamed line announced has that line's status in the report.
-}
groupedInterrupted :: Assertion
groupedInterrupted = do
    values <- either assertFailure pure fixture
    (first, second, third, unreached) <- case sort (fixtureIds values) of
        [a, b, c, d] -> pure (a, b, c, d)
        _ -> assertFailure "expected four mutants"
    let acts = (Nothing, SuiteAct (map digits [first, second, third]) (Just (ExitedWith 0))) : [(Just (digits mutant), SuiteAct [digits mutant] (Just (ExitedWith 1))) | mutant <- [first, second, third]]
        world = groupedWorld values (projectWorld values [("layout-test", suiteExecutable, acts)])
        grouped = arguments <> ["--group-duplicates"]
        concurrent = grouped <> ["--jobs=3"]
        baselines result = length [() | RanSuite view _ _ <- worldLog result, Nothing <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]]
        announcements result = [(identifier, status) | WroteProgress written <- reverse (worldLog result), line <- written, "infector:" : position : status : _ : identifier : _ <- [Text.words line], "[" `Text.isPrefixOf` position]
    (_, whole) <- campaign world grouped
    mutantRuns whole @?= [(suiteId, digits first), (suiteId, digits third)]
    (_, parallel) <- campaign world concurrent
    (reportOf parallel, sort (mutantRuns parallel)) @?= (reportOf whole, mutantRuns whole)
    -- Only two of the three mutants can run at once.
    baselines parallel @?= 4
    sort (map fst (announcements parallel)) @?= map renderMutantId [first, second, third]
    let dependent = withActs suiteExecutable ((Nothing, SuiteAct (map digits [first, second]) (Just (ExitedWith 0))) : drop 1 acts) world
    (_, waiting) <- campaign dependent concurrent
    (baselines waiting, mutantRuns waiting) @?= (2, [(suiteId, digits first)])
    (outcome, after) <- campaign (interruptedBefore Interrupt (waitsBeforeMutantRuns whole + 1) world) grouped
    let decided = Map.fromList [(first, Killed), (second, Duplicate), (third, Pending), (unreached, NotReached)]
        statuses = [Map.findWithDefault Pending mutant decided | mutant <- fixtureIds values]
        streamed = announcements after
    outcome @?= CampaignInterrupted Interrupt (DuringMutantRuns ReuseJournal (summarize statuses) 3)
    reportOf after @?= Just (RegularFile (interruptedGroupedReport values Interrupt (Map.singleton second first) statuses [[(suiteId, Killed) | mutant == first] | mutant <- fixtureIds values]))
    map fst streamed @?= map renderMutantId [first, second]
    [renderMutantStatus <$> Map.lookup identifier (Map.mapKeys renderMutantId decided) | (identifier, _) <- streamed] @?= map (Just . snd) streamed
    -- After a conclusive journal entry for the representative, only the third mutant needs a run.
    (_, resumed) <- campaign (nextCampaign 17 after) concurrent
    (baselines resumed, mutantRuns resumed, reportOf resumed) @?= (2, [(suiteId, digits third)], reportOf whole)

-- | A campaign that a signal interrupts among the mutant runs and that can't write its report, which ends with that failure as a completed campaign does.
unwritableInterruptedReport :: Assertion
unwritableInterruptedReport = do
    values <- either assertFailure pure fixture
    (_, whole) <- campaign (layoutWorld values) arguments
    (outcome, _) <- campaign (interruptedBefore Interrupt (waitsBeforeMutantRuns whole) (layoutWorld values){worldUnwritable = Set.singleton "/work/report.json"}) arguments
    outcome @?= stopped (UnwritableFile "/work/report.json")

-- | A campaign with @--fresh@ that a signal interrupts before its first mutant run, whose last line names the command that continues it.
freshInterrupted :: Assertion
freshInterrupted = do
    values <- either assertFailure pure fixture
    (_, whole) <- campaign (layoutWorld values) arguments
    (outcome, _) <- campaign (interruptedBefore Terminate (waitsBeforeMutantRuns whole) (layoutWorld values)) (arguments <> ["--fresh"])
    fst (outcomeExit outcome)
        @?= [ "infector: 1 not-reached, 3 pending"
            , "infector: interrupted by SIGTERM with 3 of the 3 mutants to measure left, and the same command without --fresh continues from the journal"
            ]

{- | A campaign whose run of the killed mutant ends by @SIGTERM@, and whose run of the survived mutant ends by @SIGKILL@.
Both runs fail, as a suite that died of a signal does, so the report holds both mutants as @killed@.
The journal keeps the record of the run that @SIGKILL@ ended and of the not-activated mutant's run, and no record of the run that @SIGTERM@ ended.
The signal that interrupts a campaign may have reached that suite before infector, so its failure proves nothing about the mutant.
The next campaign runs the killed mutant again and takes the other records.
-}
signalledRuns :: Assertion
signalledRuns = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    let acts =
            [ (Nothing, SuiteAct [digits killed, digits survived, digits notActivated] (Just (ExitedWith 0)))
            , (Just (digits killed), SuiteAct [digits killed] (Just (KilledBy 15)))
            , (Just (digits survived), SuiteAct [digits survived] (Just (KilledBy 9)))
            , (Just (digits notActivated), SuiteAct [] (Just (ExitedWith 0)))
            ]
        world = projectWorld values [("layout-test", suiteExecutable, acts)]
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    reportOf after @?= Just (RegularFile (completedReport values [Killed, Killed, NotReached, NotActivated] [[(suiteId, Killed)], [(suiteId, Killed)], [], [(suiteId, NotActivated)]]))
    sort [recordMutant record | JournalEntry record <- journalOf after] @?= sort [survived, notActivated]
    (_, rerun) <- campaign (nextCampaign 17 after) arguments
    mutantRuns rerun @?= [(suiteId, digits killed)]
