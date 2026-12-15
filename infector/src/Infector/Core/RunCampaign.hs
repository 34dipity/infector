{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The whole of @infector run@ as one program, from the arguments to how the run ended.
The program decides every step and its order, and the interpreter only answers its requests.
-}
module Infector.Core.RunCampaign (runCampaign, runCampaignWithWrapper, runCampaignWithProofs, runCampaignWithGrouping, Grouping (..)) where

import Control.Monad (ap, unless, when, (<$!>))
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust)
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
    campaignInventory,
    campaignReport,
    canonicalSuiteSetups,
    currentManifest,
    decodedCaptures,
    packageDescriptionFile,
    packageShape,
    requireBaselineSuccess,
 )
import Infector.Core.CampaignFailure (CampaignFailure (CabalDidNotStart, InvalidGitReference, InvalidReportSource, MissingManifests, MissingRequestedMutant, PlanWithoutLocalTestSuite, PluginProvisionFailed, RejectedRequestedMutant, UnknownLocalPackage, UnreadablePackage), campaignExitStatus)
import Infector.Core.CampaignProgram (
    InterfaceEvidence (UnattestedSource, UnknownInterface, UsesManifest),
    Program (Finish),
    ProjectCompiler (ProjectCompiler, compilerAbiTag),
    Step (
        AppendDurably,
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
    request,
 )
import Infector.Core.CaptureFile (CaptureFile (captureExecutable), CaptureFileFailure, decodeCaptureFile)
import Infector.Core.CaptureProtocol (RunId, runIdOf, saltLength, snapshotOf, snapshotVariables)
import Infector.Core.CommandLine (Command (GroupedRunCommand, RunCommand, ShowHelp), Grouping (GroupDuplicates, MeasureIndividually), JournalUse (DiscardJournal, ReuseJournal), ReportRequest (JsonReport, StrykerReport, reportDestination), RunOptions (optionMutant, optionMutatePackage, optionPlugin, optionReports, optionSince), UsageError (ConflictingReportDestination), parseCommandLine)
import Infector.Core.ExitStatus (ExitStatus (Interrupted))
import Infector.Core.Interruption (InterruptingSignal, Waited (Answered, InterruptedBy), waited)
import Infector.Core.MutableSources (ComponentSources (sourcesComponent), MutableSources (mutablePaths), SourceComponent (Executable, ForeignLibrary, PublicLibrary, SubLibrary), candidatePaths, configuredSources, mutableSources, testsBuildLibrary)
import Infector.Core.MutantPhase (MutantPhase (MutantDecided, PhaseComplete, RunNext), decidedFrom, startMutantPhase)
import Infector.Core.Pipeline (
    CaptureEntries (captureFileNames, failureMarkerNames),
    InterruptionPoint (BeforeMutantRuns, DuringMutantRuns),
    RunOutcome (CampaignCompleted, CampaignInterrupted, CampaignStopped, HelpRequested, UsageFailed),
    bundledPluginAbi,
    cabalRequest,
    campaignBuildPlan,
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
import Infector.Core.Report (BaselineStatus (BaselineNotRun, BaselinePassed), CampaignProgress (BaselineMeasured, CheckingMutants, InputsChanged, JournalDecided, JournalUnreadable, MutantMeasured, MutantsSelected, RunningBaselines, SuitesChanged), SuiteExecution (SuiteExecution), SuiteExecutions, encodeReportWithDuplicates, encodeStrykerWithDuplicates, progressLine, terminalReportForRun)
import Infector.Core.Result (MutantStatus (Duplicate, Equivalent, Killed, NotReached, Pending, Survived), RunObservation (runEnding), observationStatus, summarize)
import Infector.Core.SuiteRun (DeadlineRunEnding (RunEndedAs), SuiteSetup (setupArguments, setupChanges, setupExecutable, setupWorkingDirectory), baselineRun, deadlineMicroseconds, mutantRun, observeRunEnding, runEndingOf)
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
import Infector.Protocol.Manifest (Manifest (manifestPlugin, manifestSource), MutantRecord (mutantSpan), RejectedCandidate (candidateDetail, candidateReason, candidateSpan), SourceFile (sourceFilePath), rejectedCandidateId, renderRejectionReason)
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, SourceSpan, spanEndColumn, spanEndLine, spanStartLine)
import Infector.Protocol.Session (SessionDigest, encodeSession, mutableSourcePath, sessionDigest)
import Infector.Protocol.SourceText (sourceText)

{- | The campaign of these arguments, given the platform's search-path separator.

Help and usage errors finish before any project request.
@outcomeExit@ translates the outcome into output lines and an exit status.
The session covers mutable sources in local Cabal components built for the tests.
A project with multiple packages uses Cabal's dry run to resolve the local dependency graph.
It takes the environment's snapshot, 16 random bytes for the salt, and the path of the running executable.
It then makes the workspace's directories, lists the runs directory, removes a temporary file of the journal, and reads the journal, or empties the journal with @--fresh@.
It cuts off the journal's incomplete last line, removes the earlier runs that no record names, and makes the run's new directory.
It writes the @.gitignore@ and the session file.
It makes the capture directory just before it runs cabal once with the capture's environment.
It then reads the capture directory, the markers' lines, and the build's outcome.
It reads the plan and the captures and decodes the captures.
It asks for the canonical path of each suite's @bin-file@ in the plan's order and then of each capture's executable, and it takes the suites' setups.
It reads the manifests from the active local units' build outputs and checks them against the mutable files' hashes.
If any selected mutant needs measurement, two baseline runs per suite establish reach and measure the time allowed for active mutations.
The program then digests the shared inputs and each suite's executable, and takes the journal's records that match them and that the suite's deadline holds.
The mutant phase then asks for each run without a taken record, which gets a trace directory made just before it.
The run's observation comes from its ending and that directory's entries, and the program appends the run's record to the journal before the next step.
Once the mutant phase completed, the journal keeps only its matching records, and the earlier runs that none of them names go after that.
The program writes each requested format from the verified source snapshot and ends with the completed campaign's counts.
A signal that interrupts a request that waits before the first run of a mutant ends the program with that signal.
A signal that interrupts a run of a mutant ends the phase, and the journal and the runs stay unchanged.
The program then writes each requested format, where the runs, the journal's records, the proofs, and the reach decide the statuses, and every other selected mutant is @pending@.
It ends with the signal, the counts of the statuses, and the number of mutants to measure.
The program resolves relative report paths from the project root.
When both formats resolve to the same output file, it reports a usage error before running Cabal.
A campaign failure at any step ends the program with that failure.
The program writes to every target, also after a write that failed, so each target that can take the report gets it.
A target that the interpreter couldn't write then ends a completed campaign with the failure of an unwritable file.
The failure names the first such target in the order of the command line.
-}
runCampaign :: Char -> [String] -> Program RunOutcome
runCampaign separator arguments = case parseCommandLine arguments of
    Left usage -> Finish (UsageFailed usage)
    Right ShowHelp -> Finish HelpRequested
    Right (RunCommand journal options) -> launch MeasureIndividually journal options
    Right (GroupedRunCommand journal options) -> launch GroupDuplicates journal options
  where
    launch grouping journal options = fst <$> runWithOptions grouping journal (ask (ExecutablePath id)) separator options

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
runCampaignWithGrouping grouping wrapper = runWithOptions grouping ReuseJournal (ask (CanonicalPath wrapper id))

runWithOptions :: Grouping -> JournalUse -> Campaign FilePath -> Char -> RunOptions -> Program (RunOutcome, Map MutantId MutantStatus)
runWithOptions grouping journal wrapper separator options = do
    root <- request (CanonicalWorkingDirectory id)
    let outputs = reportRequests root (optionReports options)
        native = [path | JsonReport path <- outputs]
        stryker = [path | StrykerReport path <- outputs]
        destinations = fmap Set.fromList . traverse (\path -> request (ResolveReportDestination path id))
    conflict <- if null native || null stryker then pure Nothing else Set.lookupMin <$> (Set.intersection <$> destinations native <*> destinations stryker)
    case conflict of
        Just path -> pure (UsageFailed (ConflictingReportDestination path), Map.empty)
        Nothing -> do
            result <- campaignProgram (campaign grouping journal root outputs wrapper separator options)
            pure $ case result of
                Left (Failed failure) -> (CampaignStopped failure, Map.empty)
                Left (Cut signal) -> (CampaignInterrupted signal BeforeMutantRuns, Map.empty)
                Right (Completed results output) -> (CampaignCompleted (summarize results) output, results)
                Right (CutAmongRuns signal results measured) -> (CampaignInterrupted signal (DuringMutantRuns journal (summarize results) measured), results)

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
campaign :: Grouping -> JournalUse -> FilePath -> [ReportRequest] -> Campaign FilePath -> Char -> RunOptions -> Campaign CampaignEnd
campaign grouping journal root targets wrapper separator options = do
    let resolve reference = decided . maybe (Left (InvalidGitReference reference)) Right =<< await (ResolveGitCommit root reference id)
    commit <- traverse resolve (optionSince options)
    entriesAtRoot <- ask (RegularFilesIn root id)
    needsPlan <-
        if "cabal.project" `elem` entriesAtRoot || isJust (optionMutatePackage options)
            then pure True
            else not . Set.null <$> ask (ExistingRegularFiles root [planPath "."] id)
    (canonical, needsBuild) <-
        if needsPlan
            then projectSourceFiles root (optionMutatePackage options)
            else do
                description <- pathIn root <$> decided (packageDescriptionFile entriesAtRoot)
                bytes <- readBytes description
                components <- decided (snd <$> packageShape description bytes)
                if null components || (all ((== PublicLibrary) . sourcesComponent) components && testsBuildLibrary bytes)
                    then (,False) <$> sourceFiles root components
                    else projectSourceFiles root Nothing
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
    let outputs = Set.fromList [pathIn (reportPath root directory) "build" | unit <- testBuildUnits plan, Just directory <- [unitDistDir unit]]
    paths <- ask (RegularFilesInSubtrees (manifestDirectory root) outputs id)
    contents <- traverse readBytes files
    let hashes = currentHashes projectSession (fmap digestOf contents)
    (manifests, verified) <- unzip <$> traverse (manifestOf compiler (currentManifest digest hashes)) (Set.toAscList (Set.fromList (filter isManifestFile paths)))
    CampaignInventory mutants rejected traceable certifiedForBuild pairsForBuild <- decided (campaignInventory projectSession hashes manifests)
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
        writeReports duplicates baselineStatus failure verdicts report = do
            let native = encodeReportWithDuplicates duplicates baselineStatus sources failure refusals verdicts report
                stryker = either (Left . InvalidReportSource) Right (encodeStrykerWithDuplicates duplicates sources report)
                write target = do
                    let path = reportDestination target
                    bytes <- decided (case target of JsonReport _ -> Right native; StrykerReport _ -> stryker)
                    writtenFile path <$> ask (WriteFileAtomically path bytes id)
            writes <- traverse write targets
            decided (sequence_ writes)
    case (requested, concat (Map.elems refusals)) of
        (Just identifier, reason : _) | all Map.null selected -> do
            let failure = RejectedRequestedMutant identifier (renderRejectionReason (candidateReason reason)) (candidateDetail reason)
            writeReports Map.empty BaselineNotRun (Just (campaignExitStatus failure)) Map.empty (campaignReport setups ([] <$ selected))
            decided (Left failure)
        _ -> pure ()
    let numbered = numberedSuites setups
        measure directory = do
            runsBySuite <- Map.traverseWithKey (baseline directory) numbered
            reached <- decided (baselineReach traceable runsBySuite)
            pure (Map.map snd runsBySuite, reached)
        selectedIds = foldMap Map.keysSet selected
        candidates = certifiedForBuild bundledPluginBuild selectedIds
        pairs = case grouping of
            MeasureIndividually -> Set.empty
            GroupDuplicates -> pairsForBuild bundledPluginBuild selectedIds
    eligibleIds <-
        if Set.null candidates && Set.null pairs
            then pure Set.empty
            else do
                missing <- unattestedInterfaceSources compiler (Map.fromList (catMaybes verified)) paths
                let eligible excluded = Map.keysSet (Map.filter (`Set.notMember` excluded) hashes)
                let units = Set.fromList [name | unit <- testBuildUnits plan, let UnitId name = unitId unit]
                closed <- rulesPermitProof compiler digest units paths
                pure (if closed then foldMap Map.keysSet (Map.restrictKeys selected (maybe Set.empty eligible missing)) else Set.empty)
    let certified = Set.intersection candidates eligibleIds
        eligiblePairs = Set.filter (\(l, r) -> Set.member l eligibleIds && Set.member r eligibleIds) pairs
        sites = Map.unions [fmap ((path,) . mutantSpan) records | (path, records) <- Map.toList selected]
        -- The selected mutants that a suite reached, which the campaign measures and counts in its lines.
        sitesMeasured :: Map MutantId (Map Text value) -> Map MutantId (SourcePath, SourceSpan)
        sitesMeasured = Map.intersection sites . Map.filter (not . Map.null)
    (baselineStatus, proven, reach, measuring) <- case Proof.schedule (`Set.member` certified) (Set.toAscList selectedIds) of
        Proof.SkipSuites ids -> pure (BaselineNotRun, ids, Map.empty, pure (Measurement Map.empty Map.empty Map.empty Nothing))
        Proof.RunBaselines ids firstMutant rest -> do
            progress [RunningBaselines (Map.size numbered)]
            (firstDurations, firstReach) <- measure run
            (secondDurations, secondReach) <- measure (pathIn run "repeat")
            -- Each digest comes before the next read, so the campaign holds the bytes of one executable at a time.
            tool <- digestOf <$!> readBytes executable
            executables <- traverse (digestOfFile . setupExecutable) setups
            let longest = Map.unionWith max firstDurations secondDurations
                deadlines = fmap deadlineMicroseconds longest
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
                -- The measured mutants that the journal's records decide, without a mutant that may stand for a duplicate's measurement.
                journalDecisions = decidedFrom (\mutant suite -> recordObservation <$> Map.lookup (mutant, suite) (journalReused reuse)) (Map.filter (not . Map.null) reaching) `Map.withoutKeys` Set.map snd eligiblePairs
                decidedByJournal = Map.map fst journalDecisions
                -- The runs that the records of the journal's decisions stand for, which a cut phase may not reach.
                journalExecutions = Map.mapWithKey (\mutant (_, recorded) -> Map.fromList [(suite, SuiteExecution (recordObservation record) (journalRunPaths root record)) | suite <- Map.keys recorded, Just record <- [Map.lookup (mutant, suite) (journalReused reuse)]]) journalDecisions
                measuredCount = Map.size (sitesMeasured reaching)
                journaling = Journaling root (runIdOf salt) inputs executables (journalReused reuse) (Map.keysSet decidedByJournal)
            progress
                ( [BaselineMeasured suite elapsed (deadlineMicroseconds elapsed) | (suite, elapsed) <- Map.toAscList longest]
                    <> [MutantsSelected measuredCount (Map.size (Map.filter Map.null reaching)) (length ids)]
                    <> [JournalDecided (Map.size decidedByJournal) measuredCount | not (Map.null decidedByJournal)]
                    <> [InputsChanged (journalChangedInputs reuse) | not (null (journalChangedInputs reuse))]
                    <> [SuitesChanged (journalChangedSuites reuse) unreadable | not (null (journalChangedSuites reuse) && null unreadable)]
                )
            let measuredSites = sitesMeasured reaching
                carried = Carried Map.empty (Map.size decidedByJournal) []
                phase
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
    let decidedStatuses = Map.union (Map.fromDistinctAscList [(key, Equivalent) | key <- proven]) observed
        -- A cut leaves every selected mutant without a decided status pending.
        statuses = maybe decidedStatuses (const (Map.union decidedStatuses (Map.fromSet (const Pending) selectedIds))) cut
    reported <- decided (reportedFiles selected statuses)
    let finished = campaignReport setups reported
        verdicts = fmap (fmap (\(SuiteExecution observation _) -> observationStatus observation)) executions
        terminal = terminalReportForRun options executions sources reach finished
    writeReports duplicates baselineStatus (Interrupted . fst <$> cut) verdicts finished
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
measureGroups :: Journaling -> Map MutantId (SourcePath, SourceSpan) -> Carried -> Set.Set (MutantId, MutantId) -> Map MutantId (Map Text ((Int, SuiteSetup), Int)) -> Campaign PhaseEnd
measureGroups journaling sites start pairs reach = measure (PhaseEnd Map.empty Map.empty Nothing start) (Map.toAscList reach)
  where
    peers = Map.fromListWith Set.union [(r, Set.singleton l) | (l, r) <- Set.toList pairs]
    measure end [] = pure end
    measure end@(PhaseEnd _ _ (Just _) _) _ = pure end
    measure (PhaseEnd results duplicates Nothing carried) ((key, suites) : rest) =
        let observed candidate = Map.lookup candidate results `elem` [Just Killed, Just Survived]
            covered candidate = maybe False ((== Map.keysSet suites) . Map.keysSet) (Map.lookup candidate reach)
            candidates = Map.findWithDefault Set.empty key peers
         in case Proof.representative (`Map.member` reach) covered observed (Set.toAscList candidates) of
                Just peer -> do
                    announced <- announce sites (carriedLines carried) key Duplicate 0
                    measure (PhaseEnd (Map.insert key Duplicate results) (Map.insert key peer duplicates) Nothing carried{carriedLines = announced}) rest
                Nothing -> do
                    PhaseEnd measured _ cut after <- mutantPhase journaling sites carried (startMutantPhase (Map.singleton key suites))
                    measure (PhaseEnd (Map.union measured results) duplicates cut after) rest

-- | GHC's end column is exclusive, including at the start of the next line.
overlaps :: [(Int, Int)] -> SourceSpan -> Bool
overlaps ranges site = any (\(firstLine, lastLine) -> firstLine <= end && spanStartLine site <= lastLine) ranges
  where
    end = spanEndLine site - if spanEndColumn site == 1 then 1 else 0

readPlan :: FilePath -> Campaign BuildPlan
readPlan root = decided . campaignBuildPlan (planPath root) =<< readBytes (planPath root)

-- | Cabal resolves project imports, globs, flags, and local package directories in its dry run.
projectSourceFiles :: FilePath -> Maybe Text -> Campaign ([FilePath], Bool)
projectSourceFiles root selected = do
    environment <- snapshotVariables . snapshotOf <$> ask (EnvironmentEntries id)
    ending <- await (RunCabal ["test", "all:tests", "--dry-run", "--builddir=" <> buildDirectory root, "--project-dir=."] environment root id)
    decided (buildOutcome ending [])
    plan <- readPlan root
    case selected of
        Just name | name `notElem` map localPackageName (localUnits plan) -> decided (Left (UnknownLocalPackage name))
        _ -> pure ()
    if null (localTestSuites plan)
        then decided (Left PlanWithoutLocalTestSuite)
        else do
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
The elapsed time is measured in nanoseconds and includes the lifetime of the suite process.
-}
baseline :: FilePath -> Text -> (Int, SuiteSetup) -> Campaign (BaselineRun, Integer)
baseline run suite (number, setup) = do
    let trace :: FilePath
        trace = baselineTraceDirectory run number
        output :: BaselineOutputPaths
        output = baselineOutputPaths run number
    prepareSuiteDirectories trace
    start <- ask (MonotonicNanoseconds id)
    ending <- decided . startedSuite suite (setupExecutable setup) =<< await (RunSuite (baselineRun setup trace) (baselineOutputStandardOutput output) (baselineOutputStandardError output) id)
    decided (requireBaselineSuccess suite ending output)
    end <- ask (MonotonicNanoseconds id)
    traced <- ask (DirectoryEntries trace id)
    pure (BaselineRun ending traced output, end - start)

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
mutantPhase :: Journaling -> Map MutantId (SourcePath, SourceSpan) -> Carried -> MutantPhase ((Int, SuiteSetup), Int) -> Campaign PhaseEnd
mutantPhase journaling sites = phase Nothing Map.empty
  where
    root :: FilePath
    root = journalingRoot journaling

    phase :: Maybe Integer -> Map MutantId MutantStatus -> Carried -> MutantPhase ((Int, SuiteSetup), Int) -> Campaign PhaseEnd
    phase started statuses carried step = case step of
        PhaseComplete complete -> pure (PhaseEnd complete Map.empty Nothing carried)
        MutantDecided mutant status next
            | Set.member mutant (journalingDecided journaling) -> phase Nothing (Map.insert mutant status statuses) carried next
            | otherwise -> do
                elapsed <- maybe (pure 0) (\start -> subtract start <$> ask (MonotonicNanoseconds id)) started
                announced <- announce sites (carriedLines carried) mutant status elapsed
                phase Nothing (Map.insert mutant status statuses) carried{carriedLines = announced} next
        RunNext mutant suite ((number, setup), deadline) continue -> case Map.lookup (mutant, suite) (journalingReused journaling) of
            Just record -> phase started statuses carried{carriedExecutions = executed mutant suite (recordObservation record) (journalRunPaths root record)} (continue (recordObservation record))
            Nothing -> do
                let paths :: MutantRunPaths
                    paths = mutantRunPaths (runDirectory root (journalingRun journaling)) mutant number
                    trace :: FilePath
                    trace = mutantRunTrace paths
                prepareSuiteDirectories trace
                before <- ask (MonotonicNanoseconds id)
                answer <- ask (RunWithDeadline deadline (mutantRun setup trace mutant) (mutantRunStandardOutput paths) (mutantRunStandardError paths) id)
                case answer of
                    InterruptedBy signal -> pure (PhaseEnd statuses Map.empty (Just signal) carried)
                    Answered started' -> do
                        ending <- decided (startedSuite suite (setupExecutable setup) started')
                        after <- ask (MonotonicNanoseconds id)
                        observation <- decided . observeRunEnding mutant suite (runEndingOf ending) =<< ask (DirectoryEntries trace id)
                        appended <- case (ending, Map.lookup suite (journalingExecutables journaling)) of
                            (RunEndedAs _, Just (Just executable)) -> do
                                let record = JournalRecord mutant suite executable (journalingInputs journaling) (journalingRun journaling) number observation (recordedMicroseconds deadline (after - before) (runEnding observation))
                                [record] <$ appendRecord record
                            _ -> pure []
                        phase (Just (fromMaybe before started)) statuses carried{carriedExecutions = executed mutant suite observation paths, carriedRecords = appended <> carriedRecords carried} (continue observation)
      where
        executed mutant suite observation paths = Map.insertWith Map.union mutant (Map.singleton suite (SuiteExecution observation paths)) (carriedExecutions carried)

    appendRecord :: JournalRecord -> Campaign ()
    appendRecord record = decided . writtenFile (journalPath root) =<< ask (AppendDurably (journalPath root) (encodeJournalRecord record) id)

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
announce :: Map MutantId (SourcePath, SourceSpan) -> Int -> MutantId -> MutantStatus -> Integer -> Campaign Int
announce sites written mutant status elapsed = case Map.lookup mutant sites of
    Nothing -> pure written
    Just (path, site) -> (written + 1) <$ progress [MutantMeasured (written + 1) (Map.size sites) status path site mutant elapsed]

-- | Write the lines of this progress to standard error at once.
progress :: [CampaignProgress] -> Campaign ()
progress events = ask (WriteProgress (map progressLine events) ())

prepareSuiteDirectories :: FilePath -> Campaign ()
prepareSuiteDirectories trace = ask (MakeDirectories [trace, suiteTemporaryDirectory trace] ())
