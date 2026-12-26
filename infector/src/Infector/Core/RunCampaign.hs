{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The whole of @infector run@ as one program, from the arguments to how the run ended.
The program decides every step and its order, and the interpreter only answers its requests.
-}
module Infector.Core.RunCampaign (runCampaign, runCampaignWithWrapper, runCampaignWithProofs, runCampaignWithGrouping, Grouping (..)) where

import Control.Monad (ap, foldM, unless, when, (<$!>))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_, traverse_)
import Data.Kind (Type)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.BundledPlugin (bundledPluginBuild)
import Infector.Core.BuildPlan (BuildPlan (planCompilerId, planPlatform), ComponentName (ExecutableComponent, ForeignLibraryComponent, LibraryComponent, SubLibraryComponent), LocalTestSuite (suiteExecutable, suiteId), LocalUnit (localPackageName), PlanComponent (componentName), PlanUnit (unitComponents, unitDistDir, unitId), UnitId (UnitId), localTestSuites, localUnits, testBuildComponents, testBuildComponentsFor, testBuildUnits)
import Infector.Core.CabalInvocation (cabalTestCommands)
import Infector.Core.Campaign (
    BaselineRun (BaselineRun),
    CampaignInventory (CampaignInventory),
    CanonicalCapture (CanonicalCapture),
    CanonicalSuite (CanonicalSuite),
    baselineReach,
    buildOutcome,
    campaignInventoryWithDirectives,
    campaignReport,
    canonicalSuiteSetups,
    currentManifest,
    decodedCaptures,
    packageDescriptionFile,
    packageShape,
    requireBaselineSuccess,
 )
import Infector.Core.CampaignFailure (CampaignFailure (CabalDidNotStart, InvalidGitReference, InvalidReportSource, MissingManifests, MissingRequestedMutant, PlanWithoutLocalTestSuite, PluginProvisionFailed, RejectedRequestedMutant, UnknownLocalPackage, UnknownTestSuite, UnreadablePackage), campaignExitStatus)
import Infector.Core.CampaignProgram (
    InterfaceEvidence (UnattestedSource, UnknownInterface, UsesManifest),
    Program (Finish),
    ProjectCompiler (ProjectCompiler, compilerAbiTag),
    ScheduledRun (ScheduledRun),
    Step (
        AppendDurably,
        AwaitRun,
        CanonicalPath,
        CanonicalWorkingDirectory,
        DirectoriesIn,
        DirectoryEntries,
        EnvironmentEntries,
        ExecutablePath,
        ExistingRegularFiles,
        InterfaceUsesManifest,
        MakeDirectories,
        MakeNewDirectory,
        MonotonicNanoseconds,
        ProvisionPlugin,
        RandomBytes,
        ReadChangedLines,
        ReadFileBytes,
        ReadInterfaceEvidence,
        ReadProjectCompiler,
        RefreshCabalRegistration,
        RegisteredPluginLibrary,
        RegularFilesIn,
        RegularFilesInSubtrees,
        RemoveRuns,
        RemoveTemporary,
        ResolveGitCommit,
        ResolveReportDestination,
        RunCabal,
        RunSuite,
        RunWithDeadline,
        WriteFileAtomically,
        WriteFileDurably,
        WriteProgress
    ),
    SuiteOutputPaths (SuiteOutputPaths, suiteStandardError, suiteStandardOutput),
    capturedBytes,
    request,
 )
import Infector.Core.CaptureFile (CaptureFile (captureExecutable), CaptureFileFailure, decodeCaptureFile)
import Infector.Core.CaptureProtocol (RunId, runIdOf, saltLength, snapshotOf, snapshotVariables)
import Infector.Core.CommandLine (Command (CampaignCommand, ShowHelp), Grouping (GroupDuplicates, MeasureIndividually), JournalUse (DiscardJournal, ReuseJournal), ReportRequest (JsonReport, StrykerReport, reportDestination), RunOptions (optionMutant, optionMutatePackage, optionPlugin, optionReports, optionSince), RunSettings (RunSettings, runDeadlinePolicy, runJournal, runMinimumScore, runSuites), UsageError (ConflictingReportDestination), parseCommandLine)
import Infector.Core.Duration (Microseconds, Nanoseconds)
import Infector.Core.ExitStatus (ExitStatus (Interrupted), scoredExitStatus)
import Infector.Core.Interruption (InterruptingSignal, Waited (Answered, InterruptedBy), waited)
import Infector.Core.MutableSources (ComponentSources (sourcesComponent), MutableSources (mutablePaths), SourceComponent (Executable, ForeignLibrary, PublicLibrary, SubLibrary), candidatePaths, configuredSources, mutableSources, testsBuildLibrary)
import Infector.Core.MutantPhase (MutantPhase (MutantDecided, PhaseComplete, RunNext), decidedFrom, startMutantPhase)
import Infector.Core.ParallelPhase (Attempt (Confirming), Event (Concluded, Duplicated, Reused, Started), Schedule, completeRun, holdsTimeout, startSchedule, stopSchedule)
import Infector.Core.Pipeline (
    CaptureEntries (captureFileNames, failureMarkerNames),
    InterruptionPoint (BeforeMutantRuns, DuringMutantRuns),
    RunOutcome (CampaignInterrupted, CampaignStopped, HelpRequested, UsageFailed),
    bundledPluginAbi,
    cabalRequest,
    campaignBuildPlan,
    campaignCompletedWith,
    campaignEnvironment,
    captureEntries,
    currentHashes,
    markerLine,
    newRunDirectory,
    protocolPath,
    protocolSession,
    readableFile,
    reportRequests,
    reportedFiles,
    saltOfAnswer,
    startedSuite,
    usableManifest,
    writtenFile,
 )
import Infector.Core.Report (BaselineStatus (BaselineNotRun, BaselinePassed), CampaignProgress (BaselineBeyondOutputLimit, BaselineMeasured, CheckingInterference, CheckingMutants, InputsChanged, JournalDecided, JournalUnreadable, MutantMeasured, MutantsSelected, MutantsSelectedWithIgnored, ProvisioningPlugin, RunningBaselines, RunsAlone, StaleDirective, SuitesChanged), ReportAnnotations (ReportAnnotations), SuiteExecution (SuiteExecution), SuiteExecutions, encodeReportWithAnnotations, encodeStrykerWithAnnotations, progressLine, terminalReportUnder)
import Infector.Core.Result (MutantStatus (Duplicate, Equivalent, Ignored, Killed, NotReached, Pending, Survived), RunEnding (Passed), RunObservation (runEnding), observationStatus, summarize)
import Infector.Core.SuiteRun (DeadlineRunEnding (RunEndedAs), SuiteSetup (setupArguments, setupChanges, setupExecutable, setupWorkingDirectory), baselineRun, deadlineUnder, mutantRun, observeRunEnding, outputLimitBytes, runEndingOf)
import Infector.Core.Workspace (
    BaselineOutputPaths (baselineOutputStandardError, baselineOutputStandardOutput),
    CampaignInput (CompilerInput, EnvironmentInput, ManifestsInput, PluginInput, SourcesInput, ToolInput, UnitsInput),
    CampaignInputs,
    JournalLine (JournalEntry),
    JournalRecord (JournalRecord, recordObservation, recordRun),
    JournalReuse (journalChangedInputs, journalChangedSuites, journalReused),
    MutantRunPaths (mutantRunStandardError, mutantRunStandardOutput, mutantRunTrace),
    baselineOutputPaths,
    baselineTraceDirectory,
    buildDirectory,
    campaignInputs,
    captureDirectory,
    completeLines,
    decodeJournal,
    earlierRuns,
    encodeJournalRecord,
    gitignoreContent,
    gitignorePath,
    inBuildDirectory,
    isManifestFile,
    journalPath,
    journalReuse,
    journalRunPaths,
    keptRecords,
    manifestDirectory,
    mutantRunPaths,
    numberedSuites,
    pathIn,
    planPath,
    recordedMicroseconds,
    reportPath,
    runDirectory,
    runsDirectory,
    sessionFilePath,
    sessionsDirectory,
    suiteTemporaryDirectory,
 )
import Infector.Protocol.BooleanKernel qualified as Proof
import Infector.Protocol.BooleanProof (RuleScope (RuleScope), readRuleScope)
import Infector.Protocol.Digest (Digest, digestOf)
import Infector.Protocol.Manifest (IgnoreDirective (directiveMutants, directiveReason, directiveSpan), Manifest (manifestPlugin, manifestSource), MutantRecord (mutantSpan), RejectedCandidate (candidateDetail, candidateReason, candidateSpan), SourceFile (sourceFilePath), rejectedCandidateId, renderRejectionReason)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, SourceSpan, spanEndColumn, spanEndLine, spanStartLine)
import Infector.Protocol.Session (SessionDigest, encodeSession, mutableSourcePath, sessionDigest)
import Infector.Protocol.SourceText (sourceText)

{- | The campaign of these arguments, given the platform's search-path separator.

Help and the usage errors of the command line finish before any project request.
@outcomeExit@ translates the outcome into output lines and an exit status.
The session covers mutable sources in local Cabal components built for the tests.
A project with multiple packages uses Cabal's dry run to resolve the local dependency graph.
It takes the environment's snapshot, 16 random bytes for the salt, and the path of the running executable.
It then makes the workspace's directories, lists the runs directory, removes a temporary file of the journal, and reads the journal, or empties the journal with @--fresh@.
It cuts off the journal's incomplete last line, removes the earlier runs that no record names, and makes the run's new directory.
It writes the @.gitignore@ and the session file.
A campaign that names no plugin registration writes the line of the bundled plugin's provision before it asks for that provision.
It makes the capture directory just before it runs cabal once with the capture's environment.
It then reads the capture directory, the markers' lines, and the build's outcome.
It reads the plan and the captures and decodes the captures.
It asks for the canonical path of each suite's @bin-file@ in the plan's order and then of each capture's executable, and it takes the suites' setups.
With @--suite@, the campaign runs and reports the named suites alone, and its digests still cover every suite, so the journal keeps the records of the others.
It reads the manifests from the active local units' build outputs and checks them against the mutable files' hashes.
If any selected mutant needs measurement, two baseline runs per suite establish reach and measure the time allowed for active mutations.
The program then digests the shared inputs and each suite's executable, and takes the journal's records that match them and that the suite's deadline holds.
It names each suite whose larger baseline output passes the output cap before the first mutant's run, and it goes on.
The mutant phase then asks for each run without a taken record, which gets a trace directory made just before it.
The run's observation comes from its ending and that directory's entries, and the program appends the run's record to the journal before the next step.
When two mutants can run together under @--jobs@, their suites first run together without a mutation.
A suite that fails the check runs alone.
The schedule then keeps up to that many runs in flight, one of each mutant, and confirms a timeout of an overlapping run alone.
Once the mutant phase completed, the journal keeps only its matching records, and the earlier runs that none of them names go after that.
The program writes each requested format from the verified source snapshot and ends with the completed campaign's counts.
With @--min-score@, the native report records the outcome of the score comparison.
A signal that interrupts a request that waits before the first run of a mutant ends the program with that signal.
A signal that interrupts a run of a mutant ends the phase, and the journal and the runs stay unchanged.
The program then writes each requested format, where the runs, the journal's records, the proofs, and the reach decide the statuses, and every other selected mutant is @pending@.
It ends with the signal, the counts of the statuses, and the number of mutants to measure.
The program resolves relative report paths from the project root.
It asks for the canonical path of each report destination before any other step of the campaign.
A destination whose directory doesn't exist thus ends the run before the workspace, the plugin, and Cabal.
It asks first for each destination that 'inBuildDirectory' places outside the build directory, so a run that such a destination ends makes nothing.
It then makes the build directory when a destination lies directly in it, and asks for those destinations.
That choice goes by the spelling of a destination, and it resolves no @..@ and no symbolic link.
A destination that reaches the build directory by another spelling thus needs that directory to exist.
A run that ends after that step and before Cabal or the campaign puts anything into the build directory leaves it empty.
When both formats resolve to the same output file, it reports a usage error before running Cabal.
Two destinations outside the build directory decide that usage error before the program makes the directory.
The usage error leaves the build directory empty when one of the two destinations lies directly in it.
A campaign failure at any step ends the program with that failure.
The program writes to every target, also after a write that failed, so each target that can take the report gets it.
A target that the interpreter couldn't write then ends a completed campaign with the failure of an unwritable file.
The failure names the first such target in the order of the command line.
-}
runCampaign :: Char -> [String] -> Program RunOutcome
runCampaign separator arguments = case parseCommandLine arguments of
    Left usage -> Finish (UsageFailed usage)
    Right ShowHelp -> Finish HelpRequested
    Right (CampaignCommand settings options) -> fst <$> runWithOptions settings (ask (ExecutablePath id)) separator options

{- | Run a campaign inside a Haskell program using the supplied Infector CLI as Cabal's test wrapper.
Pass the platform's search path separator and interpret the program in the target project.
-}
runCampaignWithWrapper :: FilePath -> Char -> RunOptions -> Program RunOutcome
runCampaignWithWrapper wrapper separator options = fst <$> runCampaignWithProofs wrapper separator options

-- | Return a typed verdict for each selected mutant, alongside the campaign outcome.
runCampaignWithProofs :: FilePath -> Char -> RunOptions -> Program (RunOutcome, Map MutantId MutantStatus)
runCampaignWithProofs = runCampaignWithGrouping MeasureIndividually

-- | Choose whether conclusive representatives may stand for proven duplicate edits, where the campaign takes the journal's matching records.
runCampaignWithGrouping :: Grouping -> FilePath -> Char -> RunOptions -> Program (RunOutcome, Map MutantId MutantStatus)
runCampaignWithGrouping grouping wrapper = runWithOptions (RunSettings grouping ReuseJournal 1) (ask (CanonicalPath wrapper id))

runWithOptions :: RunSettings -> Campaign FilePath -> Char -> RunOptions -> Program (RunOutcome, Map MutantId MutantStatus)
runWithOptions settings wrapper separator options = do
    root <- request (CanonicalWorkingDirectory id)
    let outputs = reportRequests root (optionReports options)
        native = [path | JsonReport path <- outputs]
        stryker = [path | StrykerReport path <- outputs]
        destinations = fmap Set.fromList . traverse (\path -> request (ResolveReportDestination path id))
        ofBothFormats kept = (,) <$> destinations (filter kept native) <*> destinations (filter kept stryker)
    elsewhere <- ofBothFormats (not . inBuildDirectory root)
    inBuild <-
        if Set.null (uncurry Set.intersection elsewhere)
            then do
                when (any (inBuildDirectory root) (native <> stryker)) (request (MakeDirectories [buildDirectory root] ()))
                ofBothFormats (inBuildDirectory root)
            else pure mempty
    case Set.lookupMin (uncurry Set.intersection (elsewhere <> inBuild)) of
        Just path -> pure (UsageFailed (ConflictingReportDestination path), Map.empty)
        Nothing -> do
            result <- campaignProgram (campaign settings root outputs wrapper separator options)
            pure $ case result of
                Left (Failed failure) -> (CampaignStopped failure, Map.empty)
                Left (Cut signal) -> (CampaignInterrupted signal BeforeMutantRuns, Map.empty)
                Right (Completed results output) -> (campaignCompletedWith (runMinimumScore settings) (summarize results) output, results)
                Right (CutAmongRuns signal results measured) -> (CampaignInterrupted signal (DuringMutantRuns (runJournal settings) (summarize results) measured), results)

-- | Why a campaign stopped before its end.
type Halt :: Type
data Halt
    = -- | A step failed with this failure.
      Failed CampaignFailure
    | -- | This signal interrupted a request that waits, before the first run of a mutant.
      Cut InterruptingSignal

-- | How a campaign that reached its end ended.
type CampaignEnd :: Type
data CampaignEnd
    = -- | Every selected mutant's status and the lines of the terminal report.
      Completed (Map MutantId MutantStatus) [Text]
    | -- | This signal interrupted the mutant runs, and every selected mutant has its status, @pending@ included, beside the number of mutants to measure.
      CutAmongRuns InterruptingSignal (Map MutantId MutantStatus) Int

-- | A program that ends at its first halt and otherwise gives its value.
type Campaign :: Type -> Type

type role Campaign representational
newtype Campaign a = Campaign {campaignProgram :: Program (Either Halt a)}
    deriving stock (Functor)

instance Applicative Campaign where
    pure = Campaign . Finish . Right
    (<*>) = ap

instance Monad Campaign where
    Campaign program >>= continue = Campaign (program >>= either (Finish . Left) (campaignProgram . continue))

-- | The campaign that performs one request and gives its answer.
ask :: Step a -> Campaign a
ask = Campaign . fmap Right . request

-- | The campaign that performs one request that waits and gives its answer, where an interruption of the wait ends the campaign.
await :: Step (Waited a) -> Campaign a
await step = waited (Campaign . Finish . Left . Cut) pure =<< ask step

-- | The campaign that gives the result of a decision or ends with its failure.
decided :: Either CampaignFailure a -> Campaign a
decided = Campaign . Finish . first Failed

-- | The bytes of the file at this path, where a file that the interpreter can't read ends the campaign.
readBytes :: FilePath -> Campaign ByteString
readBytes path = decided . readableFile path =<< ask (ReadFileBytes path id)

-- | Writes these bytes to the file at this path, where a write that didn't work ends the campaign.
writeBytes :: FilePath -> ByteString -> Campaign ()
writeBytes path bytes = decided . writtenFile path =<< ask (WriteFileAtomically path bytes id)

-- | Writes these bytes to the file at this path through a synced temporary file and a synced directory, where a write that didn't work ends the campaign.
writeDurably :: FilePath -> ByteString -> Campaign ()
writeDurably path bytes = decided . writtenFile path =<< ask (WriteFileDurably path bytes id)

-- | The campaign of these run options, which ends with its results or with the results that a signal left.
campaign :: RunSettings -> FilePath -> [ReportRequest] -> Campaign FilePath -> Char -> RunOptions -> Campaign CampaignEnd
campaign settings@(RunSettings grouping journal jobs) root targets wrapper separator options = do
    let resolve reference = decided . maybe (Left (InvalidGitReference reference)) Right =<< await (ResolveGitCommit root reference id)
    commit <- traverse resolve (optionSince options)
    entriesAtRoot <- ask (RegularFilesIn root id)
    needsPlan <-
        if "cabal.project" `elem` entriesAtRoot || isJust (optionMutatePackage options) || not (Set.null (runSuites settings))
            then pure True
            else not . Set.null <$> ask (ExistingRegularFiles root [planPath "."] id)
    (canonical, needsBuild) <-
        if needsPlan
            then projectSourceFiles root (optionMutatePackage options) (runSuites settings)
            else do
                description <- pathIn root <$> decided (packageDescriptionFile entriesAtRoot)
                bytes <- readBytes description
                components <- decided (snd <$> packageShape description bytes)
                if null components || (all ((== PublicLibrary) . sourcesComponent) components && testsBuildLibrary bytes)
                    then (,False) <$> sourceFiles root components
                    else projectSourceFiles root Nothing (runSuites settings)
    rootPath <- decided (protocolPath root)
    files <- decided (Map.fromList <$> traverse (\path -> (,path) <$> protocolPath path) canonical)
    projectSession <- decided (protocolSession rootPath (Map.keysSet files))
    snapshot <- snapshotOf <$> ask (EnvironmentEntries id)
    salt <- decided . saltOfAnswer =<< ask (RandomBytes saltLength id)
    let run :: FilePath
        run = runDirectory root (runIdOf salt)
        captures :: FilePath
        captures = captureDirectory run
        sessionBytes :: ByteString
        sessionBytes = encodeSession projectSession
        digest :: SessionDigest
        digest = sessionDigest sessionBytes
    environment <- decided (campaignEnvironment separator salt captures snapshot)
    executable <- wrapper
    ask (MakeDirectories [sessionsDirectory root, runsDirectory root] ())
    runs <- ask (DirectoryEntries (runsDirectory root) id)
    directories <- ask (DirectoriesIn (runsDirectory root) id)
    opened <- openJournal root journal
    let earlier = earlierRuns (runIdOf salt) runs
        named = Set.fromList (map recordRun (openedRecords opened))
        -- The earlier runs that stay until the measurement completes: those that a record names, and every one when the campaign can't read the journal.
        remaining = if isJust (openedBytes opened) then Set.fromList (filter (`Set.member` named) earlier) else Set.fromList earlier
        -- The earlier runs whose entries are directories themselves, the only ones whose records the campaign takes.
        present = Set.fromList (earlierRuns (runIdOf salt) directories)
    case filter (`Set.notMember` remaining) earlier of
        [] -> pure ()
        unnamed -> ask (RemoveRuns (runsDirectory root) unnamed ())
    decided . newRunDirectory run =<< ask (MakeNewDirectory run id)
    writeBytes (gitignorePath root) gitignoreContent
    writeBytes (sessionFilePath root digest) sessionBytes
    ask (MakeDirectories [captures] ())
    projectCompiler@(ProjectCompiler compiler _ _) <- decided . maybe (Left CabalDidNotStart) Right =<< await (ReadProjectCompiler root id)
    plugin <- case optionPlugin options of
        Just location -> pure location
        Nothing -> do
            abi <- decided (bundledPluginAbi projectCompiler)
            progress [ProvisioningPlugin]
            decided . either (Left . PluginProvisionFailed) Right =<< await (ProvisionPlugin compiler abi id)
    library <- decided . either (Left . PluginProvisionFailed) Right =<< await (RegisteredPluginLibrary root compiler plugin id)
    let (buildArgs, testArgs) = cabalTestCommands (Just library) (cabalRequest plugin root digest executable)
    when needsBuild $ do
        built <- await (RunCabal buildArgs environment root id)
        decided (buildOutcome built [])
    ending <- await (RunCabal testArgs environment root id)
    entries <- decided . captureEntries =<< ask (DirectoryEntries captures id)
    markerLines <- traverse (fmap markerLine . readBytes . pathIn captures) (failureMarkerNames entries)
    decided (buildOutcome ending markerLines)
    progress [CheckingMutants]
    plan <- readPlan root
    let suites = localTestSuites plan
    captureFiles <- traverse (captureOf . pathIn captures) (captureFileNames entries)
    decoded <- decided (decodedCaptures suites captureFiles)
    canonicalSuites <- traverse canonicalSuiteOf suites
    canonicalCaptures <- traverse canonicalCaptureOf decoded
    setups <- decided (canonicalSuiteSetups separator salt snapshot canonicalSuites canonicalCaptures)
    let chosen = if Set.null (runSuites settings) then setups else Map.restrictKeys setups (runSuites settings)
        outputs = Set.fromList [pathIn (reportPath root directory) "build" | unit <- testBuildUnits plan, Just directory <- [unitDistDir unit]]
    paths <- ask (RegularFilesInSubtrees (manifestDirectory root) outputs id)
    contents <- traverse readBytes files
    let hashes = currentHashes projectSession (fmap digestOf contents)
    (manifests, verified) <- unzip <$> traverse (manifestOf compiler (currentManifest digest hashes)) (Set.toAscList (Set.fromList (filter isManifestFile paths)))
    (CampaignInventory mutants rejected traceable certifiedForBuild pairsForBuild, directives) <- decided (campaignInventoryWithDirectives projectSession hashes manifests)
    let staleDirectives = Map.filter (not . null) (filter (Set.null . directiveMutants) <$> directives)
    unless (Map.null staleDirectives) (progress [StaleDirective path (directiveSpan directive) (directiveReason directive) | (path, found) <- Map.toAscList staleDirectives, directive <- found])
    let requested = optionMutant options
        requestedRejected path = filter (\candidate -> maybe True (\identifier -> rejectedCandidateId path candidate == Just identifier) requested)
        byId = maybe mutants (\identifier -> fmap (`Map.restrictKeys` Set.singleton identifier) mutants) requested
        refusedById = Map.mapWithKey requestedRejected rejected
    for_ requested $ \identifier ->
        when (all Map.null byId && all null refusedById) (decided (Left (MissingRequestedMutant identifier)))
    changes <- traverse (\resolved -> await (ReadChangedLines root resolved (Map.keys mutants) id)) commit
    let selected = maybe byId (\ranges -> Map.intersectionWith (\lines' -> Map.filter (overlaps lines' . mutantSpan)) ranges byId) changes
        refusals = maybe refusedById (\ranges -> Map.intersectionWith (\lines' -> filter (overlaps lines' . candidateSpan)) ranges refusedById) changes
        sources = Map.fromList [(file, source) | (path, bytes) <- Map.toList contents, Just file <- [mutableSourcePath projectSession path], Just source <- [sourceText bytes]]
        writeReports duplicates reasons baselineStatus failure verdicts report = do
            let annotations = ReportAnnotations duplicates reasons staleDirectives
                native = encodeReportWithAnnotations annotations baselineStatus sources failure refusals verdicts report
                stryker = either (Left . InvalidReportSource) Right (encodeStrykerWithAnnotations annotations sources report)
                write target = do
                    let path = reportDestination target
                    bytes <- decided (case target of JsonReport _ -> Right native; StrykerReport _ -> stryker)
                    writtenFile path <$> ask (WriteFileAtomically path bytes id)
            writes <- traverse write targets
            decided (sequence_ writes)
    case (requested, concat (Map.elems refusals)) of
        (Just identifier, reason : _) | all Map.null selected -> do
            let failure = RejectedRequestedMutant identifier (renderRejectionReason (candidateReason reason)) (candidateDetail reason)
            writeReports Map.empty Map.empty BaselineNotRun (Just (campaignExitStatus failure)) Map.empty (campaignReport chosen ([] <$ selected))
            decided (Left failure)
        _ -> pure ()
    let numbered = numberedSuites chosen
        measure directory = do
            runsBySuite <- Map.traverseWithKey (baseline directory) numbered
            reached <- decided (baselineReach traceable runsBySuite)
            pure (Map.map snd runsBySuite, reached)
        selectedIds = foldMap Map.keysSet selected
        matched = foldMap (foldMap directiveMutants) directives
        -- A missing manifest rules out both the directive and a proof for its edits.
        unmatched = selectedIds `Set.difference` matched
        candidates = certifiedForBuild bundledPluginBuild unmatched
        pairs = case grouping of
            MeasureIndividually -> Set.empty
            GroupDuplicates -> pairsForBuild bundledPluginBuild unmatched
        proving = not (Set.null candidates && Set.null pairs)
    missing <-
        if proving || not (Set.disjoint matched selectedIds)
            then unattestedInterfaceSources compiler (Map.fromList (catMaybes verified)) paths
            else pure Nothing
    let attested = maybe Set.empty (\excluded -> Map.keysSet (Map.filter (`Set.notMember` excluded) hashes)) missing
        reasons = Map.restrictKeys (ignoreReasons (Map.restrictKeys directives attested)) selectedIds
        ignoredIds = Map.keysSet reasons
    eligibleIds <-
        if proving
            then do
                let units = Set.fromList [name | unit <- testBuildUnits plan, let UnitId name = unitId unit]
                closed <- rulesPermitProof compiler digest units paths
                pure (if closed then foldMap Map.keysSet (Map.restrictKeys selected attested) else Set.empty)
            else pure Set.empty
    let certified = Set.intersection candidates eligibleIds
        eligiblePairs = Set.filter (\(l, r) -> Set.member l eligibleIds && Set.member r eligibleIds) pairs
        sites = Map.unions [fmap ((path,) . mutantSpan) records | (path, records) <- Map.toList selected]
        -- The selected mutants that a suite reached, which the campaign measures and counts in its lines.
        sitesMeasured :: Map MutantId (Map Text value) -> Map MutantId (SourcePath, SourceSpan)
        sitesMeasured = Map.intersection sites . Map.filter (not . Map.null)
    (baselineStatus, proven, reach, measuring) <- case Proof.schedule (`Set.member` certified) (Set.toAscList (selectedIds `Set.difference` ignoredIds)) of
        Proof.SkipSuites ids -> pure (BaselineNotRun, ids, Map.empty, pure (Measurement Map.empty Map.empty Map.empty Nothing))
        Proof.RunBaselines ids firstMutant rest -> do
            progress [RunningBaselines (Map.size numbered)]
            (firstBaselines, firstReach) <- measure run
            (secondBaselines, secondReach) <- measure (pathIn run "repeat")
            -- Each digest comes before the next read, so the campaign holds the bytes of one executable at a time.
            tool <- digestOf <$!> readBytes executable
            executables <- traverse (digestOfFile . setupExecutable) setups
            let largest = Map.unionWith (\(time, written) (time', written') -> (max time time', max written written')) firstBaselines secondBaselines
                deadlines = fmap (deadlineUnder (runDeadlinePolicy settings) . fst) largest
                scheduled = Map.intersectionWith (,) numbered deadlines
                measured = Set.fromDistinctAscList (firstMutant : rest)
                reaching = fmap (Map.intersection scheduled) (Map.restrictKeys (Map.unionWith Map.union firstReach secondReach) measured)
                inputDigest :: CampaignInput -> Digest
                inputDigest ToolInput = tool
                inputDigest PluginInput = shownDigest (Set.toAscList (Set.fromList [show (manifestPlugin manifest) | ((_, Just manifest), Just _) <- zip manifests verified]))
                inputDigest CompilerInput = shownDigest (planCompilerId plan, planPlatform plan, compilerAbiTag projectCompiler)
                inputDigest UnitsInput = shownDigest (Set.toAscList (Set.fromList [name | unit <- testBuildUnits plan, let UnitId name = unitId unit]))
                inputDigest ManifestsInput = shownDigest [(path, digestOf bytes) | Just (path, bytes) <- verified]
                inputDigest SourcesInput = shownDigest (digest, Map.toAscList hashes)
                inputDigest EnvironmentInput = shownDigest [(suite, setupArguments setup, setupWorkingDirectory setup, Map.toAscList (setupChanges setup)) | (suite, setup) <- Map.toAscList setups]
                inputs = campaignInputs inputDigest
                reuse = journalReuse inputs executables deadlines present requested (openedRecords opened)
                unreadable = Map.keys (Map.filter null executables)
                -- The measured mutants that the journal's records decide.
                recordDecisions = decidedFrom (\mutant suite -> recordObservation <$> Map.lookup (mutant, suite) (journalReused reuse)) (Map.filter (not . Map.null) reaching)
                -- The measured mutants that the journal's records decide, without a mutant that may stand for a duplicate's measurement.
                journalDecisions = recordDecisions `Map.withoutKeys` Set.map snd eligiblePairs
                -- Each measured mutant's earlier representative, whose status the mutant waits for.
                heads = representatives eligiblePairs reaching
                -- A conclusive record of a representative saves its duplicates the check as well.
                conclusive key = Map.lookup key decidedByJournal `elem` [Just Killed, Just Survived]
                saved = Map.keysSet recordDecisions <> Map.keysSet (Map.filter conclusive heads)
                runnable = Map.filter (not . Map.null) reaching `Map.withoutKeys` saved
                {- A representative never overlaps any of its dependents.
                Each running mutant accounts for a distinct leaf in the forest of remaining dependencies.
                Apply the bound to each suite too, including runs that an inconclusive representative can release.
                -}
                slots possible = min jobs (Set.size (possible `Set.difference` Set.fromList (Map.elems (Map.restrictKeys heads possible))))
                limit = slots (Map.keysSet runnable)
                bySuite = Map.unionsWith Set.union [Map.fromDistinctAscList [(suite, Set.singleton mutant) | suite <- Map.keys reached, Map.notMember (mutant, suite) (journalReused reuse)] | (mutant, reached) <- Map.toList runnable]
                overlapping = Map.intersectionWith (,) scheduled (Map.map slots bySuite)
                decidedByJournal = Map.map fst journalDecisions
                -- The runs that the records of the journal's decisions stand for, which a cut phase may not reach.
                journalExecutions = Map.mapWithKey (\mutant (_, recorded) -> Map.fromList [(suite, SuiteExecution (recordObservation record) (journalRunPaths root record)) | suite <- Map.keys recorded, Just record <- [Map.lookup (mutant, suite) (journalReused reuse)]]) journalDecisions
                measuredCount = Map.size (sitesMeasured reaching)
                journaling = Journaling root (runIdOf salt) inputs executables (journalReused reuse) (Map.keysSet decidedByJournal)
            progress
                ( concat
                    [ BaselineMeasured suite elapsed deadline : [BaselineBeyondOutputLimit suite written | written > outputLimitBytes]
                    | (suite, ((elapsed, written), deadline)) <- Map.toAscList (Map.intersectionWith (,) largest deadlines)
                    ]
                    <> [ if Set.null ignoredIds
                            then MutantsSelected measuredCount (Map.size (Map.filter Map.null reaching)) (length ids)
                            else MutantsSelectedWithIgnored measuredCount (Map.size (Map.filter Map.null reaching)) (length ids) (Set.size ignoredIds)
                       ]
                    <> [JournalDecided (Map.size decidedByJournal) measuredCount | not (Map.null decidedByJournal)]
                    <> [InputsChanged (journalChangedInputs reuse) | not (null (journalChangedInputs reuse))]
                    <> [SuitesChanged (journalChangedSuites reuse) unreadable | not (null (journalChangedSuites reuse) && null unreadable)]
                )
            let measuredSites = sitesMeasured reaching
                carried = Carried Map.empty (Map.size decidedByJournal) []
                phase
                    | jobs > 1 && limit > 1 = do
                        progress [CheckingInterference (Map.size overlapping) limit]
                        alone <- interferingSuites (pathIn run "concurrent") limit [(suite, value) | (suite, (value, count)) <- Map.toAscList overlapping, _ <- [1 .. min limit count]]
                        unless (Set.null alone) (progress (map RunsAlone (Set.toAscList alone)))
                        measureConcurrently journaling measuredSites carried limit alone heads reaching
                    | Set.null eligiblePairs = mutantPhase journaling measuredSites carried (startMutantPhase reaching)
                    | otherwise = measureGroups journaling measuredSites carried eligiblePairs reaching
                {- Once the measurement completed, the journal keeps only the records that hold, and then the earlier runs that none of them names go.
                The journal's new bytes reach the storage before any run goes, so no stop leaves a record that names a removed run.
                A measurement that a signal cut keeps the journal and the runs unchanged, with the statuses that the runs, the records, and the reach decide.
                -}
                compacted = do
                    PhaseEnd results duplicates cut after <- phase
                    case cut of
                        Just signal -> pure (Measurement (Map.unions [results, decidedByJournal, Map.map (const NotReached) (Map.filter Map.null reaching)]) (Map.union (carriedExecutions after) journalExecutions) duplicates (Just (signal, measuredCount)))
                        Nothing -> do
                            let appended = reverse (carriedRecords after)
                                kept = keptRecords inputs executables (Set.insert (runIdOf salt) present) (openedRecords opened <> appended)
                                bytes = foldMap encodeJournalRecord kept
                                keptRuns = Set.fromList (map recordRun kept)
                            when (Just bytes /= fmap (<> foldMap encodeJournalRecord appended) (openedBytes opened)) (writeDurably (journalPath root) bytes)
                            case filter (`Set.notMember` keptRuns) (Set.toAscList remaining) of
                                [] -> pure ()
                                stale -> ask (RemoveRuns (runsDirectory root) stale ())
                            pure (Measurement results (carriedExecutions after) duplicates Nothing)
            pure (BaselinePassed, ids, reaching, compacted)
    Measurement observed executions duplicates cut <- measuring
    let decidedStatuses = Map.unions [Map.fromDistinctAscList [(key, Equivalent) | key <- proven], Map.fromSet (const Ignored) ignoredIds, observed]
        -- A cut leaves every selected mutant without a decided status pending.
        statuses = maybe decidedStatuses (const (Map.union decidedStatuses (Map.fromSet (const Pending) selectedIds))) cut
    reported <- decided (reportedFiles selected statuses)
    let finished = campaignReport chosen reported
        verdicts = fmap (fmap (\(SuiteExecution observation _) -> observationStatus observation)) executions
        terminal = terminalReportUnder (runDeadlinePolicy settings) reasons options executions sources reach finished
        -- An interruption takes precedence over the partial score.
        gate = (`scoredExitStatus` summarize statuses) <$> runMinimumScore settings
    writeReports duplicates reasons baselineStatus (maybe gate (Just . Interrupted . fst) cut) verdicts finished
    pure (maybe (Completed statuses terminal) (\(signal, measuredCount) -> CutAmongRuns signal statuses measuredCount) cut)

{- | What the measurement of the mutants gives: the statuses that it decided, the runs, and the duplicates.
A measurement that a signal cut also gives the signal and the number of mutants to measure.
-}
type Measurement :: Type
data Measurement = Measurement (Map MutantId MutantStatus) SuiteExecutions (Map MutantId MutantId) (Maybe (InterruptingSignal, Int))

-- | How the mutant phase ended: the statuses that it decided, the duplicates, the signal that cut it if one did, and what it carries on.
type PhaseEnd :: Type
data PhaseEnd = PhaseEnd (Map MutantId MutantStatus) (Map MutantId MutantId) (Maybe InterruptingSignal) Carried

{- | Each selected ID either runs through the ordinary measurement path or refers to an earlier conclusive run.
A duplicate gets its line at once with a time of zero, since it has no run.
A signal that cuts a mutant's phase ends the measurement with the statuses decided before it.
-}
measureGroups :: Journaling -> Map MutantId (SourcePath, SourceSpan) -> Carried -> Set.Set (MutantId, MutantId) -> Map MutantId (Map Text ((Int, SuiteSetup), Microseconds)) -> Campaign PhaseEnd
measureGroups journaling sites start pairs reach = measure (PhaseEnd Map.empty Map.empty Nothing start) (Map.toAscList reach)
  where
    peers = peersOf pairs
    measure end [] = pure end
    measure end@(PhaseEnd _ _ (Just _) _) _ = pure end
    measure (PhaseEnd results duplicates Nothing carried) ((key, suites) : rest) =
        let observed candidate = Map.lookup candidate results `elem` [Just Killed, Just Survived]
         in case representativeOf peers reach observed key suites of
                Just peer -> do
                    announced <- announce sites (carriedLines carried) key Duplicate 0
                    measure (PhaseEnd (Map.insert key Duplicate results) (Map.insert key peer duplicates) Nothing carried{carriedLines = announced}) rest
                Nothing -> do
                    PhaseEnd measured _ cut after <- mutantPhase journaling sites carried (startMutantPhase (Map.singleton key suites))
                    measure (PhaseEnd (Map.union measured results) duplicates cut after) rest

-- | The proven pairs by the later mutant of each, with the earlier ones whose measurement may stand for its.
peersOf :: Set.Set (MutantId, MutantId) -> Map MutantId (Set.Set MutantId)
peersOf pairs = Map.fromListWith Set.union [(r, Set.singleton l) | (l, r) <- Set.toList pairs]

{- | The representative whose measurement stands for this mutant's, given the peers, the reach, and which mutants count as conclusive.
The first peer in the reach decides, and it stands only with the same reaching suites as the mutant and as conclusive.
-}
representativeOf :: Map MutantId (Set.Set MutantId) -> Map MutantId (Map Text value) -> (MutantId -> Bool) -> MutantId -> Map Text value -> Maybe MutantId
representativeOf peers reach conclusive key suites = Proof.representative (`Map.member` reach) covered conclusive (Set.toAscList (Map.findWithDefault Set.empty key peers))
  where
    covered candidate = maybe False ((== Map.keysSet suites) . Map.keysSet) (Map.lookup candidate reach)

-- | Each mutant's earlier representative, whose conclusive status the schedule waits for before the mutant's measurement.
representatives :: Set.Set (MutantId, MutantId) -> Map MutantId (Map Text value) -> Map MutantId MutantId
representatives pairs reach = Map.mapMaybeWithKey (\key -> representativeOf peers reach (< key) key) reach
  where
    peers = peersOf pairs

{- | The statuses that the mutant phase gives with up to this many runs in flight, where the schedule decides each start, and these suites go alone.
Each start gets a trace directory made just before its first wait.
A confirmation takes its suite's number plus the count of suites, so its files never replace those of the run that it confirms.
Each completion's observation comes from its ending and its trace directory, and its record goes to the journal before the next start.
A timeout that waits for its confirmation gets no record and no place among the runs, so only the confirmation counts.
Elapsed time starts with the mutant's first run in the current campaign and ends with the run that decides it.
Without a run the time is zero.
A signal ends the starts, and the runs still in flight complete and decide before the phase ends with the signal.
-}
measureConcurrently :: Journaling -> Map MutantId (SourcePath, SourceSpan) -> Carried -> Int -> Set.Set Text -> Map MutantId MutantId -> Map MutantId (Map Text ((Int, SuiteSetup), Microseconds)) -> Campaign PhaseEnd
measureConcurrently journaling sites start jobs alone heads reach = uncurry (react 0 (PhaseEnd Map.empty Map.empty Nothing start) Map.empty Map.empty) (startSchedule jobs alone reused heads reach)
  where
    root :: FilePath
    root = journalingRoot journaling

    reused :: MutantId -> Text -> Maybe RunObservation
    reused mutant suite = recordObservation <$> Map.lookup (mutant, suite) (journalingReused journaling)

    -- Take the events at this reading of the clock, given the start of each mutant's first run, and then wait for the next completion.
    react :: Nanoseconds -> PhaseEnd -> Map MutantId Nanoseconds -> Map MutantId (ScheduledRun Completion) -> [Event ((Int, SuiteSetup), Microseconds)] -> Schedule ((Int, SuiteSetup), Microseconds) -> Campaign PhaseEnd
    react now end starts flights events schedule = do
        (taken, waiting) <- foldM (apply now starts) (end, flights) events
        case nonEmpty (Map.elems waiting) of
            Nothing -> pure taken
            Just runs -> do
                completion <- ask (AwaitRun runs)
                let mutant = completedMutant completion
                    suite = completedSuite completion
                    paths = completedPaths completion
                    began = completedStart completion
                    ended = completedEnd completion
                    others = Map.delete mutant waiting
                    PhaseEnd statuses duplicates cut carried = taken
                case completedAnswer completion of
                    InterruptedBy signal -> react now (PhaseEnd statuses duplicates (Just (fromMaybe signal cut)) carried) starts others [] (stopSchedule schedule)
                    Answered started -> do
                        ending <- decided (startedSuite suite (setupExecutable (completedSetup completion)) started)
                        (observation, record) <- observeRun journaling mutant suite (completedFileNumber completion) (completedDeadline completion) (mutantRunTrace paths) ending (ended - began)
                        let kept = not (holdsTimeout (completedAttempt completion) observation)
                            after
                                | kept = carried{carriedExecutions = executed mutant suite (SuiteExecution observation paths) (carriedExecutions carried), carriedRecords = maybeToList record <> carriedRecords carried}
                                | otherwise = carried
                        when kept (traverse_ (appendRecord root) record)
                        uncurry (react ended (PhaseEnd statuses duplicates cut after) (Map.insertWith (\_ first' -> first') mutant began starts) others) (completeRun mutant observation schedule)

    apply :: Nanoseconds -> Map MutantId Nanoseconds -> (PhaseEnd, Map MutantId (ScheduledRun Completion)) -> Event ((Int, SuiteSetup), Microseconds) -> Campaign (PhaseEnd, Map MutantId (ScheduledRun Completion))
    apply now starts (end@(PhaseEnd statuses duplicates cut carried), flights) event = case event of
        Started mutant suite ((number, setup), deadline) attempt -> do
            let shown = if attempt == Confirming then number + Map.size (journalingExecutables journaling) else number
                paths = mutantRunPaths (runDirectory root (journalingRun journaling)) mutant shown
                trace = mutantRunTrace paths
            prepareSuiteDirectories trace
            let completion began ended answer =
                    Completion
                        { completedMutant = mutant
                        , completedSuite = suite
                        , completedSetup = setup
                        , completedFileNumber = shown
                        , completedDeadline = deadline
                        , completedPaths = paths
                        , completedAttempt = attempt
                        , completedStart = began
                        , completedEnd = ended
                        , completedAnswer = answer
                        }
            pure (end, Map.insert mutant (ScheduledRun deadline (mutantRun setup trace mutant) (mutantOutputs paths) completion) flights)
        Reused mutant suite ->
            let execution record = SuiteExecution (recordObservation record) (journalRunPaths root record)
             in pure (PhaseEnd statuses duplicates cut (maybe carried (\record -> carried{carriedExecutions = executed mutant suite (execution record) (carriedExecutions carried)}) (Map.lookup (mutant, suite) (journalingReused journaling))), flights)
        Concluded mutant status
            | Set.member mutant (journalingDecided journaling) -> pure (PhaseEnd (Map.insert mutant status statuses) duplicates cut carried, flights)
            | otherwise -> do
                announced <- announce sites (carriedLines carried) mutant status (maybe 0 (now -) (Map.lookup mutant starts))
                pure (PhaseEnd (Map.insert mutant status statuses) duplicates cut carried{carriedLines = announced}, flights)
        Duplicated mutant representative -> do
            announced <- announce sites (carriedLines carried) mutant Duplicate 0
            pure (PhaseEnd (Map.insert mutant Duplicate statuses) (Map.insert mutant representative duplicates) cut carried{carriedLines = announced}, flights)

{- | A completed run of a mutant in a suite.
The interpreter supplies the last three fields, two readings of the clock and the answer.
It has no 'Show' instance, since the setup holds an environment.
-}
type Completion :: Type
data Completion = Completion
    { completedMutant :: MutantId
    , completedSuite :: Text
    , completedSetup :: SuiteSetup
    , completedFileNumber :: Int
    , completedDeadline :: Microseconds
    , completedPaths :: MutantRunPaths
    , completedAttempt :: Attempt
    , completedStart :: Nanoseconds
    , completedEnd :: Nanoseconds
    , completedAnswer :: Waited (Maybe DeadlineRunEnding)
    }

{- | The suites that failed or timed out beside other runs, from runs without an active mutant in this directory, at most this many at once.
Each run gets its own number among the directory's baselines and the deadline of its suite's runs, and the next run starts as one ends.
The check never reads a trace, so it changes neither the reach nor any deadline.
A suite that doesn't start fails the campaign, and a signal ends it before the first mutant run.
-}
interferingSuites :: FilePath -> Int -> [(Text, ((Int, SuiteSetup), Microseconds))] -> Campaign (Set.Set Text)
interferingSuites directory jobs = check Set.empty Map.empty . zip [1 ..]
  where
    check :: Set.Set Text -> Map Int (ScheduledRun (Waited (Int, Text, FilePath, Maybe DeadlineRunEnding))) -> [(Int, (Text, ((Int, SuiteSetup), Microseconds)))] -> Campaign (Set.Set Text)
    check failing flights queue = case queue of
        (index, (suite, ((_, setup), deadline))) : rest | Map.size flights < jobs -> do
            let trace = baselineTraceDirectory directory index
                output = baselineOutputPaths directory index
            prepareSuiteDirectories trace
            check failing (Map.insert index (ScheduledRun deadline (baselineRun setup trace) (baselineOutputs output) (\_ _ answer -> (index,suite,setupExecutable setup,) <$> answer)) flights) rest
        _ -> case nonEmpty (Map.elems flights) of
            Nothing -> pure failing
            Just runs -> do
                (index, suite, executable, started) <- await (AwaitRun runs)
                ending <- decided (startedSuite suite executable started)
                check (if ending == RunEndedAs Passed then failing else Set.insert suite failing) (Map.delete index flights) queue

-- | The distinct reasons of the directives that ignore each mutant, in source order.
ignoreReasons :: Map SourcePath [IgnoreDirective] -> Map MutantId Text
ignoreReasons directives =
    Text.intercalate (Text.pack " | ")
        <$> Map.fromListWith (\later earlier -> earlier <> filter (`notElem` earlier) later) [(mutant, [directiveReason directive]) | directive <- concat (Map.elems directives), mutant <- Set.toList (directiveMutants directive)]

-- | GHC's end column is exclusive, including at the start of the next line.
overlaps :: [(Int, Int)] -> SourceSpan -> Bool
overlaps ranges site = any (\(firstLine, lastLine) -> firstLine <= end && spanStartLine site <= lastLine) ranges
  where
    end = spanEndLine site - if spanEndColumn site == 1 then 1 else 0

readPlan :: FilePath -> Campaign BuildPlan
readPlan root = decided . campaignBuildPlan (planPath root) =<< readBytes (planPath root)

{- | Cabal resolves project imports, globs, flags, and local package directories in its dry run.
A package name or a suite id that the resulting plan lacks ends the campaign before the build for the tests.
-}
projectSourceFiles :: FilePath -> Maybe Text -> Set.Set Text -> Campaign ([FilePath], Bool)
projectSourceFiles root selected suites = do
    environment <- snapshotVariables . snapshotOf <$> ask (EnvironmentEntries id)
    ending <- await (RunCabal ["test", "all:tests", "--dry-run", "--builddir=" <> buildDirectory root, "--project-dir=."] environment root id)
    decided (buildOutcome ending [])
    plan <- readPlan root
    case selected of
        Just name | name `notElem` map localPackageName (localUnits plan) -> decided (Left (UnknownLocalPackage name))
        _ -> pure ()
    let existing = Set.fromList (map suiteId (localTestSuites plan))
    if Set.null existing
        then decided (Left PlanWithoutLocalTestSuite)
        else do
            for_ (Set.lookupMin (suites `Set.difference` existing)) $ \name ->
                decided (Left (UnknownTestSuite name (Set.toAscList existing)))
            for_ (testBuildUnits plan) $ \unit ->
                when (any (isLibrary . componentName) (unitComponents unit)) $
                    for_ (unitDistDir unit) $ \directory ->
                        ask (RefreshCabalRegistration (buildDirectory root) (planCompilerId plan) (unitId unit) (reportPath root directory) ())
            let built = testBuildComponents plan
                mutable = testBuildComponentsFor selected plan
            packages <- traverse (packageFiles plan mutable) (Map.keys built)
            pure (concat packages, any (any isInternalLibrary) built)
  where
    isLibrary LibraryComponent = True
    isLibrary kind = isInternalLibrary kind
    isInternalLibrary SubLibraryComponent{} = True
    isInternalLibrary _ = False
    packageFiles plan mutable key@(path, flags) = do
        let directory = reportPath root path
        description <- pathIn directory <$> (decided . packageDescriptionFile =<< ask (RegularFilesIn directory id))
        components <- decided . first (UnreadablePackage description) . configuredSources (planPlatform plan) (planCompilerId plan) flags =<< readBytes description
        case Map.lookup key mutable of
            Nothing -> pure []
            Just built -> sourceFiles directory [component | component <- components, Set.member (componentNameOf (sourcesComponent component)) built]

    componentNameOf kind = case kind of
        PublicLibrary -> LibraryComponent
        SubLibrary name -> SubLibraryComponent name
        ForeignLibrary name -> ForeignLibraryComponent name
        Executable name -> ExecutableComponent name

sourceFiles :: FilePath -> [ComponentSources] -> Campaign [FilePath]
sourceFiles directory components = do
    existing <- ask (ExistingRegularFiles directory (candidatePaths components) id)
    traverse (\relative -> ask (CanonicalPath (pathIn directory relative) id)) (Set.toAscList (mutablePaths (mutableSources (`Set.member` existing) components)))

-- | A capture file with its capture or its decoding failure, where a capture file that the interpreter can't read ends the campaign.
captureOf :: FilePath -> Campaign (FilePath, Either CaptureFileFailure CaptureFile)
captureOf path = (path,) . decodeCaptureFile <$> readBytes path

-- | A local test suite with the canonical path of its @bin-file@, which the program asks for, or with nothing for a suite without a @bin-file@.
canonicalSuiteOf :: LocalTestSuite -> Campaign CanonicalSuite
canonicalSuiteOf suite = CanonicalSuite (suiteId suite) <$> traverse (\binFile -> ask (CanonicalPath binFile id)) (suiteExecutable suite)

{- | A decoded capture with the canonical path of the executable that cabal started, which the program asks for.
The executable is absolute here, since 'decodedCaptures' already refused a capture whose executable doesn't start with @/@.
The program asks for the executable as cabal passed it, and an executable that names no entry ends the run with the request's fixed line.
-}
canonicalCaptureOf :: (FilePath, CaptureFile) -> Campaign CanonicalCapture
canonicalCaptureOf (path, capture) = CanonicalCapture path capture <$> ask (CanonicalPath (Text.unpack (captureExecutable capture)) id)

-- | Keep the bytes attested by GHC so other compilation ways can attest the same manifest.
manifestOf :: FilePath -> (Manifest -> Bool) -> FilePath -> Campaign ((FilePath, Maybe Manifest), Maybe (FilePath, ByteString))
manifestOf compiler current path = do
    bytes <- ask (ReadFileBytes path id)
    let manifest = usableManifest bytes
    verified <- case (bytes, manifest) of
        (Just contents, Just value) | current value -> do
            matches <- await (InterfaceUsesManifest compiler path contents id)
            unless matches (decided (Left (MissingManifests ((sourceFilePath (manifestSource value), [path]) :| []) [])))
            pure (Just (path, contents))
        _ -> pure Nothing
    pure ((path, manifest), verified)

-- | Require a closed set of rule-free local imports or disabled rewriting in every compilation.
rulesPermitProof :: FilePath -> SessionDigest -> Set.Set Text -> [FilePath] -> Campaign Bool
rulesPermitProof compiler session units paths = do
    observations <- traverse readScope interfaces
    pure $ case sequence observations of
        Just scopes@(_ : _) -> all (\(RuleScope off _) -> off) scopes || all (\(RuleScope _ imports) -> maybe False (all (`Set.member` units)) imports) scopes
        _ -> False
  where
    interfaces = Set.toAscList (Set.fromList (filter compilerInterface paths))
    readScope interface = do
        let (prefix, _) = Text.breakOnEnd (Text.singleton '.') (Text.pack interface)
            vanilla = Text.unpack prefix <> "hi.infector-rules"
            own = interface <> ".infector-rules"
        direct <- verify interface own
        case direct of
            Nothing | own /= vanilla -> verify interface vanilla
            _ -> pure direct
    verify interface witness = do
        bytes <- ask (ReadFileBytes witness id)
        case bytes of
            Just content | Just scope <- readRuleScope bundledPluginBuild session content -> do
                evidence <- await (ReadInterfaceEvidence compiler interface (Just (witness, content)) id)
                pure (if evidence == UsesManifest then Just scope else Nothing)
            _ -> pure Nothing

compilerInterface :: FilePath -> Bool
compilerInterface path = ".hi" `isSuffixOf` path || "_hi" `isSuffixOf` path

{- | A compilation without a matching manifest excludes its source from certification.
An unreadable source fingerprint excludes all candidates.
-}
unattestedInterfaceSources :: FilePath -> Map FilePath ByteString -> [FilePath] -> Campaign (Maybe (Set.Set Digest))
unattestedInterfaceSources compiler verified paths = do
    let pending =
            [ (path, fmap (companion,) (Map.lookup companion verified))
            | path <- Set.toAscList (Set.fromList paths)
            , let (stem, _) = Text.breakOnEnd (Text.singleton '.') (Text.pack path)
            , compilerInterface path
            , Map.notMember (path <> ".infector.json") verified
            , let companion = Text.unpack stem <> "hi.infector.json"
            ]
    evidence <- traverse (\(path, manifest) -> await (ReadInterfaceEvidence compiler path manifest id)) pending
    pure (Set.fromList . concat <$> traverse source evidence)
  where
    source UsesManifest = Just []
    source (UnattestedSource digest) = Just [digest]
    source UnknownInterface = Nothing

{- | The baseline run of the suite with this id, number, and setup, in a trace directory made just before the run.
Beside it come the elapsed time, which includes the lifetime of the suite process, and the bytes of the run's two output files together.
-}
baseline :: FilePath -> Text -> (Int, SuiteSetup) -> Campaign (BaselineRun, (Nanoseconds, Integer))
baseline run suite (number, setup) = do
    let trace :: FilePath
        trace = baselineTraceDirectory run number
        output :: BaselineOutputPaths
        output = baselineOutputPaths run number
    prepareSuiteDirectories trace
    start <- ask (MonotonicNanoseconds id)
    ending <- decided . startedSuite suite (setupExecutable setup) =<< await (RunSuite (baselineRun setup trace) (baselineOutputs output) id)
    decided (requireBaselineSuccess suite ending output)
    end <- ask (MonotonicNanoseconds id)
    traced <- ask (DirectoryEntries trace id)
    written <- Campaign (Right <$> capturedBytes (baselineOutputs output))
    pure (BaselineRun ending traced output, (end - start, written))

-- | The output files of a suite's baseline.
baselineOutputs :: BaselineOutputPaths -> SuiteOutputPaths
baselineOutputs output = SuiteOutputPaths{suiteStandardOutput = baselineOutputStandardOutput output, suiteStandardError = baselineOutputStandardError output}

-- | The output files of a run of a mutant.
mutantOutputs :: MutantRunPaths -> SuiteOutputPaths
mutantOutputs paths = SuiteOutputPaths{suiteStandardOutput = mutantRunStandardOutput paths, suiteStandardError = mutantRunStandardError paths}

-- | What the mutant phase needs to take the journal's records instead of runs and to journal its own runs.
type Journaling :: Type
data Journaling = Journaling
    { journalingRoot :: FilePath
    , journalingRun :: RunId
    , journalingInputs :: CampaignInputs
    , journalingExecutables :: Map Text (Maybe Digest)
    -- ^ The digest of each suite's executable, where a suite whose executable the campaign couldn't read has none, so its runs get no record.
    , journalingReused :: Map (MutantId, Text) JournalRecord
    , journalingDecided :: Set.Set MutantId
    -- ^ The measured mutants that the records decide, which get no line of their own.
    }

-- | What the mutant phase carries from one mutant to the next.
type Carried :: Type
data Carried = Carried
    { carriedExecutions :: SuiteExecutions
    , carriedLines :: Int
    -- ^ The count of the measured mutants' lines written so far.
    , carriedRecords :: [JournalRecord]
    -- ^ The records that the phase appended to the journal, the newest first.
    }

{- | The statuses that the mutant phase gives from this step on, where each run gets a trace directory made just before it.
A pair of a mutant and a suite with a reused record takes the record's observation and output files instead of a run.
Each run appends its record to the journal before the phase takes its next step, and an append that didn't work ends the campaign.
A run whose process an interrupting signal ended gets no record, so a later campaign runs it again, though its observation counts here as any other's.
A record holds the run's time from clock readings just before and after the run, or the deadline of a run that timed out.
Each decision of a measured mutant that the records didn't decide writes its line after the lines written so far, whose count comes first.
The result ends with what the phase carries on.
A mutant's time runs from the clock reading before this process's first run of it to one at its decision, and it's zero without such a run.
A signal that interrupts a run ends the phase with the statuses decided before it, and the interrupted run gets no record.
-}
mutantPhase :: Journaling -> Map MutantId (SourcePath, SourceSpan) -> Carried -> MutantPhase ((Int, SuiteSetup), Microseconds) -> Campaign PhaseEnd
mutantPhase journaling sites = phase Nothing Map.empty
  where
    root :: FilePath
    root = journalingRoot journaling

    phase :: Maybe Nanoseconds -> Map MutantId MutantStatus -> Carried -> MutantPhase ((Int, SuiteSetup), Microseconds) -> Campaign PhaseEnd
    phase started statuses carried step = case step of
        PhaseComplete complete -> pure (PhaseEnd complete Map.empty Nothing carried)
        MutantDecided mutant status next
            | Set.member mutant (journalingDecided journaling) -> phase Nothing (Map.insert mutant status statuses) carried next
            | otherwise -> do
                elapsed <- maybe (pure 0) (\start -> subtract start <$> ask (MonotonicNanoseconds id)) started
                announced <- announce sites (carriedLines carried) mutant status elapsed
                phase Nothing (Map.insert mutant status statuses) carried{carriedLines = announced} next
        RunNext mutant suite ((number, setup), deadline) continue -> case Map.lookup (mutant, suite) (journalingReused journaling) of
            Just record -> phase started statuses carried{carriedExecutions = executed mutant suite (SuiteExecution (recordObservation record) (journalRunPaths root record)) (carriedExecutions carried)} (continue (recordObservation record))
            Nothing -> do
                let paths :: MutantRunPaths
                    paths = mutantRunPaths (runDirectory root (journalingRun journaling)) mutant number
                    trace :: FilePath
                    trace = mutantRunTrace paths
                prepareSuiteDirectories trace
                before <- ask (MonotonicNanoseconds id)
                answer <- ask (RunWithDeadline deadline (mutantRun setup trace mutant) (mutantOutputs paths) id)
                case answer of
                    InterruptedBy signal -> pure (PhaseEnd statuses Map.empty (Just signal) carried)
                    Answered started' -> do
                        ending <- decided (startedSuite suite (setupExecutable setup) started')
                        after <- ask (MonotonicNanoseconds id)
                        (observation, record) <- observeRun journaling mutant suite number deadline trace ending (after - before)
                        traverse_ (appendRecord root) record
                        phase (Just (fromMaybe before started)) statuses carried{carriedExecutions = executed mutant suite (SuiteExecution observation paths) (carriedExecutions carried), carriedRecords = maybeToList record <> carriedRecords carried} (continue observation)

{- | The observation of a finished run of a mutant from its ending and its trace directory's entries, and the record that the journal takes of it.
A run whose process an interrupting signal ended gets no record, and neither does a run of a suite whose executable the campaign couldn't read.
The record holds the run's number among the run's files, and the deadline or this time of the run.
-}
observeRun :: Journaling -> MutantId -> Text -> Int -> Microseconds -> FilePath -> DeadlineRunEnding -> Nanoseconds -> Campaign (RunObservation, Maybe JournalRecord)
observeRun journaling mutant suite number deadline trace ending elapsed = do
    observation <- decided . observeRunEnding mutant suite (runEndingOf ending) =<< ask (DirectoryEntries trace id)
    pure . (observation,) $ case (ending, Map.lookup suite (journalingExecutables journaling)) of
        (RunEndedAs _, Just (Just executable)) -> Just (JournalRecord mutant suite executable (journalingInputs journaling) (journalingRun journaling) number observation (recordedMicroseconds deadline elapsed (runEnding observation)))
        _ -> Nothing

-- | The runs with this mutant's execution in this suite, which replaces an earlier one of that pair.
executed :: MutantId -> Text -> SuiteExecution -> SuiteExecutions -> SuiteExecutions
executed mutant suite execution = Map.insertWith Map.union mutant (Map.singleton suite execution)

-- | Append the record to the journal of the project at this root, where an append that didn't work ends the campaign.
appendRecord :: FilePath -> JournalRecord -> Campaign ()
appendRecord root record = decided . writtenFile (journalPath root) =<< ask (AppendDurably (journalPath root) (encodeJournalRecord record) id)

-- | The journal as the campaign found it.
type OpenedJournal :: Type
data OpenedJournal = OpenedJournal
    { openedBytes :: Maybe ByteString
    -- ^ The journal's complete lines, which are empty without a journal, and nothing when the campaign can't read the journal.
    , openedRecords :: [JournalRecord]
    }

{- | The journal when the campaign starts, after the removal of a temporary file that an earlier write left.
With @--fresh@, the campaign writes an empty journal.
Otherwise it cuts off an incomplete last line, which a stop in the middle of an append leaves, so the next append starts a line of its own.
A campaign that can't read the journal writes a line, takes none of its records, and changes nothing until its measurement completes.
A write that didn't work ends the campaign.
-}
openJournal :: FilePath -> JournalUse -> Campaign OpenedJournal
openJournal root use = do
    ask (RemoveTemporary path ())
    case use of
        DiscardJournal -> OpenedJournal (Just mempty) [] <$ writeDurably path mempty
        ReuseJournal -> do
            existing <- ask (ExistingRegularFiles root [journalPath "."] id)
            if Set.null existing
                then pure (OpenedJournal (Just mempty) [])
                else do
                    contents <- ask (ReadFileBytes path id)
                    case contents of
                        Nothing -> OpenedJournal Nothing [] <$ progress [JournalUnreadable path]
                        Just bytes -> do
                            let complete = completeLines bytes
                            when (complete /= bytes) (writeDurably path complete)
                            pure (OpenedJournal (Just complete) [record | JournalEntry record <- decodeJournal complete])
  where
    path :: FilePath
    path = journalPath root

-- | The digest of the bytes of the file at this path, or nothing when the interpreter can't read it, taken before the campaign's next request.
digestOfFile :: FilePath -> Campaign (Maybe Digest)
digestOfFile path = do
    contents <- ask (ReadFileBytes path id)
    case contents of
        Nothing -> pure Nothing
        Just bytes -> pure $! Just $! digestOf bytes

-- | The digest of a value's 'Show' rendering, which stands for an input that the tool's own bytes fix the rendering of.
shownDigest :: (Show a) => a -> Digest
shownDigest = digestOf . encodeUtf8 . Text.pack . show

{- | Write the line of a measured mutant's decision after this many lines, and give the count with that line.
A mutant that no suite reached has no site in the map, so it gets no line and leaves the count unchanged.
-}
announce :: Map MutantId (SourcePath, SourceSpan) -> Int -> MutantId -> MutantStatus -> Nanoseconds -> Campaign Int
announce sites written mutant status elapsed = case Map.lookup mutant sites of
    Nothing -> pure written
    Just (path, site) -> (written + 1) <$ progress [MutantMeasured (written + 1) (Map.size sites) status path site mutant elapsed]

-- | Write the lines of this progress to standard error at once.
progress :: [CampaignProgress] -> Campaign ()
progress events = ask (WriteProgress (map progressLine events) ())

prepareSuiteDirectories :: FilePath -> Campaign ()
prepareSuiteDirectories trace = ask (MakeDirectories [trace, suiteTemporaryDirectory trace] ())
