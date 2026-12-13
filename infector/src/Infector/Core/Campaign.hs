{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The decisions of @infector run@ between its command line and its report, each a pure function of what the adapters read.
Each decision gives its result or the 'CampaignFailure' that stops the campaign.
When more than one failure applies to one decision, the decision names one of them, and which one stays unspecified unless its own documentation fixes an order.
-}
module Infector.Core.Campaign (
    packageDescriptionFile,
    packageShape,
    buildOutcome,
    decodedCaptures,
    CanonicalSuite (..),
    CanonicalCapture (..),
    canonicalSuiteSetups,
    campaignMutants,
    campaignCandidates,
    CampaignInventory (..),
    campaignInventory,
    campaignInventoryWithDirectives,
    currentManifest,
    BaselineRun (..),
    requireBaselineSuccess,
    baselineReach,
    campaignReport,
) where

import Control.Monad (foldM, unless, when)
import Data.ByteString (ByteString)
import Data.Foldable (toList, traverse_)
import Data.Kind (Type)
import Data.List (isPrefixOf, isSuffixOf, nub, sort, sortOn, (\\))
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (LocalTestSuite)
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
        ConflictingMutantId,
        DisagreeingManifests,
        DuplicateCaptures,
        MissingManifests,
        MissingPackageDescription,
        MixedPluginBuilds,
        ModuleInternalError,
        PackageWithoutTestSuite,
        PlanWithoutLocalTestSuite,
        SharedSuiteExecutable,
        SuiteWithoutCapture,
        SuiteWithoutExecutable,
        UndecodableCapture,
        UnknownTracedMutant,
        UnreadablePackage,
        UnresolvableCapture
    ),
 )
import Infector.Core.CaptureFile (
    CaptureFile (captureArguments, captureExecutable, captureObservation, captureRun, captureWorkingDirectory),
    CaptureFileFailure,
 )
import Infector.Core.CaptureProtocol (Salt, Snapshot)
import Infector.Core.EnvironmentChange (Resolution (resolvedChanges, resolvedEnvironment), resolveObservation)
import Infector.Core.MutableSources (ComponentSources, packageContents)
import Infector.Core.Report (Report (Report), ReportedMutant (ReportedMutant), SuiteRecord (SuiteRecord))
import Infector.Core.Result (MutantStatus)
import Infector.Core.SuiteRun (
    ProcessEnding (ExitedWith, KilledBy),
    SuiteSetup (SuiteSetup, setupArguments, setupChanges, setupEnvironment, setupExecutable, setupWorkingDirectory),
 )
import Infector.Core.Workspace (BaselineOutputPaths (baselineOutputStandardError, baselineOutputStandardOutput))
import Infector.Protocol.BooleanProof (ProofInput (PeerProof), certifiesPair, certifiesPositions)
import Infector.Protocol.Digest (Digest)
import Infector.Protocol.Manifest (
    IgnoreDirective (IgnoreDirective, directiveMutants, directiveReason, directiveSpan),
    Instrumentation (instrumentationMutants, instrumentationRejected),
    Manifest (manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented, InternalError),
    MutantRecord (mutantOccurrences, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantVariant),
    PluginIdentity (pluginBuild),
    RejectedCandidate (RejectedCandidate),
    RejectionReason (PartialOccurrence),
    SourceFile (sourceFileHash, sourceFilePath),
    moduleIgnoreDirectives,
    moduleProofInputs,
    mutantRecordId,
 )
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, parseMutantId)
import Infector.Protocol.Session (Session, SessionDigest, encodeSession, mutableSourcePath, sessionDigest, sessionMutableFiles)

{- | The one package description of the project root, given the names of the root's regular files.
Exactly one name must end in @.cabal@ and start with a character other than @.@.
cabal 3.16 finds no package in a name that starts with @.@, such as @.cabal@ itself, so such a name never counts.
No such name fails with @MissingPackageDescription@, and more than one fails with @AmbiguousPackageDescriptions@ and their names in ascending order.
-}
packageDescriptionFile :: [FilePath] -> Either CampaignFailure FilePath
packageDescriptionFile names = case sort [name | name <- names, ".cabal" `isSuffixOf` name, not ("." `isPrefixOf` name)] of
    [] -> Left MissingPackageDescription
    [name] -> Right name
    several -> Left (AmbiguousPackageDescriptions several)

{- | The test suites and the component sources of the package description at this path with these bytes, from one parse of the description.
The names of the test suites follow the order of the description, and the components equal what @componentSources@ gives for the bytes.
A package without a test suite fails with @PackageWithoutTestSuite@ before cabal starts.
A description that Cabal-syntax can't read fails with @UnreadablePackage@.
-}
packageShape :: FilePath -> ByteString -> Either CampaignFailure (NonEmpty Text, [ComponentSources])
packageShape path bytes = case packageContents bytes of
    Left failure -> Left (UnreadablePackage path failure)
    Right (names, components) -> maybe (Left (PackageWithoutTestSuite path)) (\suites -> Right (suites, components)) (nonEmpty names)

{- | Whether the campaign goes on after the build, given how cabal ended, or nothing when cabal didn't start, and the lines of the failure markers in the capture directory.
A marker fails with @CaptureFailed@ and the markers' lines in ascending order, whatever cabal's ending was.
Otherwise cabal that didn't start fails with @CabalDidNotStart@, and a status other than 0 fails with @BuildFailedWithStatus@, the status 4.
A signal fails with @CabalKilledBy@, the status 5, since the signal ended cabal before cabal reported a result of the build.
Otherwise the campaign goes on.
-}
buildOutcome :: Maybe ProcessEnding -> [Text] -> Either CampaignFailure ()
buildOutcome ending markerLines
    | not (null markerLines) = Left (CaptureFailed (sort markerLines))
    | otherwise = case ending of
        Nothing -> Left CabalDidNotStart
        Just (ExitedWith 0) -> Right ()
        Just (ExitedWith status) -> Left (BuildFailedWithStatus status)
        Just (KilledBy signal) -> Left (CabalKilledBy signal)

{- | The decoded captures in ascending order of their paths, which the matching of suites and captures needs before it asks for any canonical path.
A plan without a local test suite fails with @PlanWithoutLocalTestSuite@ before any capture counts, since a campaign without a suite has nothing to run.
A capture that doesn't decode fails with @UndecodableCapture@ and its path, the first in ascending order.
After every capture decoded, a capture whose executable doesn't start with @/@ fails with @CaptureWithRelativeExecutable@, its path, and the executable.
That capture is the first such one in ascending order, and the program asks for no canonical path after that failure.
The real cabal passed an absolute path in each measurement, and a relative one can't give the suite cabal's first argument and a reliable resolution at once.
-}
decodedCaptures :: [LocalTestSuite] -> [(FilePath, Either CaptureFileFailure CaptureFile)] -> Either CampaignFailure [(FilePath, CaptureFile)]
decodedCaptures suites files = do
    when (null suites) (Left PlanWithoutLocalTestSuite)
    captures <- traverse (\(path, result) -> either (Left . UndecodableCapture path) (Right . (path,)) result) (sortOn fst files)
    case [(path, captureExecutable capture) | (path, capture) <- captures, not ("/" `Text.isPrefixOf` captureExecutable capture)] of
        (path, executable) : _ -> Left (CaptureWithRelativeExecutable path executable)
        [] -> Right captures

-- | A local test suite with the canonical path of its @bin-file@, or nothing for a suite without a @bin-file@.
type CanonicalSuite :: Type
data CanonicalSuite = CanonicalSuite
    { canonicalSuiteId :: Text
    , canonicalBinFile :: Maybe FilePath
    }
    deriving stock (Eq, Show)

-- | A decoded capture with the path of its file and the canonical path of the executable that cabal started.
type CanonicalCapture :: Type
data CanonicalCapture = CanonicalCapture
    { canonicalCapturePath :: FilePath
    , canonicalCapture :: CaptureFile
    , canonicalCaptureExecutable :: FilePath
    }

{- | Each local test suite with its capture, matched by the canonical path of the file that both name.
The decision takes the separator, the salt, the snapshot, each suite with its canonical @bin-file@, and each decoded capture with its canonical executable.
A capture belongs to the suite whose @bin-file@ names the same file, whatever the spelling of either path.

The failures keep their order.
A plan without a local test suite fails with @PlanWithoutLocalTestSuite@.
More than one capture of one canonical executable fails with @DuplicateCaptures@, the canonical path, and the captures' paths in ascending order.
More than one suite with one canonical @bin-file@ fails with @SharedSuiteExecutable@, the canonical path, and the suites' ids in ascending order.
In ascending order of the suites' ids, a suite without a @bin-file@ fails with @SuiteWithoutExecutable@, and a suite without a capture fails with @SuiteWithoutCapture@.
A capture whose executable names no suite's file fails with @CaptureWithoutSuite@ and its path, the first in ascending order.
A capture that doesn't resolve with the salt and the snapshot fails with @UnresolvableCapture@ and its path.

The result maps each suite's id to its setup.
The setup's executable is the capture's executable as cabal spelled it, so a suite gets the same first argument as under plain cabal.
The setup also holds the captured arguments and working directory, the resolved environment, and the changes.
No failure holds a value of the environment.
-}
canonicalSuiteSetups :: Char -> Salt -> Snapshot -> [CanonicalSuite] -> [CanonicalCapture] -> Either CampaignFailure (Map Text SuiteSetup)
canonicalSuiteSetups separator salt snapshot suites captures = do
    when (null suites) (Left PlanWithoutLocalTestSuite)
    byExecutable <- Map.traverseWithKey oneCapture (Map.fromListWith (flip (<>)) [(canonicalCaptureExecutable capture, capture :| []) | capture <- capturesInOrder])
    traverse_ (uncurry oneSuite) (Map.toAscList (Map.fromListWith (flip (<>)) [(binFile, canonicalSuiteId suite :| []) | suite <- suitesInOrder, Just binFile <- [canonicalBinFile suite]]))
    matched <- traverse (matchedWith byExecutable) suitesInOrder
    let suiteFiles :: Set FilePath
        suiteFiles = Set.fromList [binFile | (_, binFile, _) <- matched]
    case [canonicalCapturePath capture | capture <- capturesInOrder, canonicalCaptureExecutable capture `Set.notMember` suiteFiles] of
        path : _ -> Left (CaptureWithoutSuite path)
        [] -> Right ()
    Map.fromList <$> traverse resolved matched
  where
    capturesInOrder :: [CanonicalCapture]
    capturesInOrder = sortOn canonicalCapturePath captures

    suitesInOrder :: [CanonicalSuite]
    suitesInOrder = sortOn canonicalSuiteId suites

    -- The one capture of a canonical executable, where more than one are duplicates in ascending order of their paths.
    oneCapture :: FilePath -> NonEmpty CanonicalCapture -> Either CampaignFailure CanonicalCapture
    oneCapture executable group = case group of
        capture :| [] -> Right capture
        _ -> Left (DuplicateCaptures executable (map canonicalCapturePath (toList group)))

    -- The one suite of a canonical bin-file, where more than one share it in ascending order of their ids.
    oneSuite :: FilePath -> NonEmpty Text -> Either CampaignFailure ()
    oneSuite binFile group = case group of
        _ :| [] -> Right ()
        _ -> Left (SharedSuiteExecutable binFile (toList group))

    matchedWith :: Map FilePath CanonicalCapture -> CanonicalSuite -> Either CampaignFailure (Text, FilePath, CanonicalCapture)
    matchedWith byExecutable (CanonicalSuite suite binFile) = case binFile of
        Nothing -> Left (SuiteWithoutExecutable suite)
        Just file -> maybe (Left (SuiteWithoutCapture suite)) (Right . (suite,file,)) (Map.lookup file byExecutable)

    resolved :: (Text, FilePath, CanonicalCapture) -> Either CampaignFailure (Text, SuiteSetup)
    resolved (suite, _, CanonicalCapture path capture _) = case resolveObservation separator salt snapshot (captureRun capture) (captureObservation capture) of
        Left failure -> Left (UnresolvableCapture path failure)
        Right resolution ->
            Right
                ( suite
                , SuiteSetup
                    { setupExecutable = Text.unpack (captureExecutable capture)
                    , setupArguments = map Text.unpack (captureArguments capture)
                    , setupWorkingDirectory = Text.unpack (captureWorkingDirectory capture)
                    , setupEnvironment = resolvedEnvironment resolution
                    , setupChanges = resolvedChanges resolution
                    }
                )

{- | The mutants of each mutable file.
The decision takes the session, the current hash of each mutable file, and each manifest file's path with its manifest.
A manifest file comes with nothing when the program can't use it, because the interpreter can't read it or it doesn't decode.

A manifest is current when it decodes and its session digest is the session's.
Its source path must also be a mutable file, and its source hash must be that file's current hash.
The decision ignores every other manifest, so a manifest file without a manifest never fails a campaign in which every mutable file has a current manifest.
A mutable file without a current manifest fails with @MissingManifests@.
That failure names each such file with the manifests that were stale for it and names every manifest file without a manifest, all in ascending order.
A mutable file without a current hash has no current manifest.

A current manifest with the outcome @internal-error@ fails with @ModuleInternalError@ and the module's detail.
Current manifests from different builds of the plugin fail with @MixedPluginBuilds@ and their paths in ascending order.
Manifests of one file in the same unit must agree or fail with @DisagreeingManifests@.
An edit is runnable when every unit that compiled the file installed its switch.
The result keys the mutants by their ids: equal records with one id count once, and different records with one id fail with @ConflictingMutantId@.

The result maps each mutable file's source path to its mutants by id, a file without mutants included.
One map keyed by id over all files holds every record with its file, so two different records with one id conflict also when they come from two files.
Only a collision of the 64-bit digest can give two files one id, and that case takes the same code as the tested case of one file.
-}
campaignMutants :: Session -> Map SourcePath Digest -> [(FilePath, Maybe Manifest)] -> Either CampaignFailure (Map SourcePath (Map MutantId MutantRecord))
campaignMutants session hashes files = runnableMutants <$> campaignInventory session hashes files

-- | Collect refusals from the same current manifests that supply the accepted mutants.
campaignCandidates :: Session -> Map SourcePath Digest -> [(FilePath, Maybe Manifest)] -> Either CampaignFailure (Map SourcePath (Map MutantId MutantRecord), Map SourcePath [RejectedCandidate])
campaignCandidates session hashes files = do
    inventory <- campaignInventory session hashes files
    pure (runnableMutants inventory, refusedCandidates inventory)

-- | A switch present in only some units can emit a baseline trace.
type CampaignInventory :: Type
data CampaignInventory = CampaignInventory
    { runnableMutants :: Map SourcePath (Map MutantId MutantRecord)
    , refusedCandidates :: Map SourcePath [RejectedCandidate]
    , traceableMutants :: Set MutantId
    , certifiedMutants :: Digest -> Set MutantId -> Set MutantId
    -- ^ Selected mutants certified in every relevant unit by the requested compiler adapter.
    , certifiedPairs :: Digest -> Set MutantId -> Set (MutantId, MutantId)
    -- ^ The two independent specializations agree in every compilation of the file.
    }

-- | Reconcile the current manifests across build units to identify runnable mutations, rejected candidates, and traceable IDs.
campaignInventory :: Session -> Map SourcePath Digest -> [(FilePath, Maybe Manifest)] -> Either CampaignFailure CampaignInventory
campaignInventory campaignSession hashes = fmap fst . campaignInventoryWithDirectives campaignSession hashes

{- | List each file's directives in source order alongside the inventory.
Keep a runnable mutant under a directive when every unit agrees on the span and the nonblank reason.
A directive without a match is stale.
-}
campaignInventoryWithDirectives :: Session -> Map SourcePath Digest -> [(FilePath, Maybe Manifest)] -> Either CampaignFailure (CampaignInventory, Map SourcePath [IgnoreDirective])
campaignInventoryWithDirectives campaignSession hashes files = do
    case nonEmpty [(file, sort (Map.findWithDefault [] file stale)) | file <- Set.toAscList mutable, file `Map.notMember` current] of
        Just missing -> Left (MissingManifests missing (sort [path | (path, Nothing) <- files]))
        Nothing -> Right ()
    let currentManifests = sortOn fst (concat (Map.elems current))
    case nub (map (manifestPlugin . snd) currentManifests) of
        _ : _ : _ -> Left (MixedPluginBuilds (map fst currentManifests))
        _ -> Right ()
    byUnit <- Map.traverseWithKey unitOutcomes current
    byId <- foldM withRecord Map.empty [(mutantRecordId file record, (file, record)) | (file, units) <- Map.toList byUnit, result <- Map.elems units, record <- instrumentationMutants result]
    let switched = Map.fromListWith Map.union [(file, Map.singleton identifier record) | (identifier, (file, record)) <- Map.toList byId]
        reconcile file units =
            let installed = fmap (Set.fromList . map (mutantRecordId file) . instrumentationMutants) units
                classify identifier record = case Map.keys (Map.filter (Set.notMember identifier) installed) of
                    [] -> Left record
                    missing ->
                        Right
                            ( RejectedCandidate
                                (mutantOperator record)
                                (mutantVariant record)
                                (mutantSpan record)
                                (mutantOriginal record)
                                (Just (mutantReplacement record))
                                PartialOccurrence
                                ("not instrumented in " <> Text.intercalate ", " missing)
                            )
                (shared, partial) = Map.mapEitherWithKey classify (Map.findWithDefault Map.empty file switched)
                mergeRefusals :: [RejectedCandidate] -> [RejectedCandidate] -> [RejectedCandidate]
                mergeRefusals seen more = seen <> (more \\ seen)
                refusals = foldl' mergeRefusals [] (fmap instrumentationRejected units)
             in (shared, Map.elems partial <> refusals)
        reconciled = Map.mapWithKey reconcile byUnit
        certified :: Set MutantId -> SourcePath -> [(FilePath, Manifest)] -> Set MutantId
        certified selected file entries =
            Set.fromList
                [ key
                | (key, record) <- Map.toList (Map.restrictKeys (maybe Map.empty fst (Map.lookup file reconciled)) selected)
                , all (maybe False (certifiesPositions (mutantOccurrences record)) . Map.lookup key . moduleProofInputs . manifestOutcome . snd) entries
                ]
        forBuild expected selected
            | all ((== expected) . pluginBuild . manifestPlugin . snd) currentManifests = Set.unions (Map.elems (Map.mapWithKey (certified selected) current))
            | otherwise = Set.empty
        pairs :: Set MutantId -> SourcePath -> [(FilePath, Manifest)] -> Set (MutantId, MutantId)
        pairs selected file entries = case entries of
            [] -> Set.empty
            (_, first) : _ ->
                Set.fromList
                    [ (left, right)
                    | (left, inputs) <- Map.toAscList (moduleProofInputs (manifestOutcome first))
                    , left `Set.member` selectedKeys
                    , right <- Set.toList (Set.fromList [key | PeerProof key _ _ _ _ <- inputs, key > left, key `Set.member` selectedKeys])
                    , Just l <- [Map.lookup left records]
                    , Just r <- [Map.lookup right records]
                    , all (maybe False (certifiesPair right (mutantOccurrences l) (mutantOccurrences r)) . Map.lookup left . moduleProofInputs . manifestOutcome . snd) entries
                    ]
          where
            records = maybe Map.empty fst (Map.lookup file reconciled)
            selectedKeys = Set.intersection selected (Map.keysSet records)
        pairsForBuild expected selected
            | all ((== expected) . pluginBuild . manifestPlugin . snd) currentManifests =
                Set.unions (Map.elems (Map.mapWithKey (pairs selected) current))
            | otherwise = Set.empty
        directives :: SourcePath -> [(FilePath, Manifest)] -> [IgnoreDirective]
        directives file entries =
            [IgnoreDirective site reason (agreed key) | key@(site, reason) <- Set.toAscList (foldMap Map.keysSet matches)]
          where
            installed = maybe Set.empty (Map.keysSet . fst) (Map.lookup file reconciled)
            matches =
                [ Map.fromListWith Set.union [((directiveSpan d, directiveReason d), directiveMutants d) | d <- moduleIgnoreDirectives (manifestOutcome entry)]
                | (_, entry) <- entries
                ]
            agreed key@(_, reason)
                | Text.null (Text.strip reason) = Set.empty
                | otherwise = foldr (Set.intersection . Map.findWithDefault Set.empty key) installed matches
        inventory = CampaignInventory (fmap fst reconciled) (fmap snd reconciled) (Map.keysSet byId) forBuild pairsForBuild
    pure (inventory, Map.filter (not . null) (Map.mapWithKey directives current))
  where
    digest :: SessionDigest
    digest = sessionDigest (encodeSession campaignSession)

    mutable :: Set SourcePath
    mutable = Set.fromList (mapMaybe (mutableSourcePath campaignSession) (Set.toList (sessionMutableFiles campaignSession)))

    -- The decoded manifests of mutable files by their source paths, each with its path.
    decoded :: [(SourcePath, (FilePath, Manifest))]
    decoded = [(sourceFilePath (manifestSource manifest), (path, manifest)) | (path, Just manifest) <- files, sourceFilePath (manifestSource manifest) `Set.member` mutable]

    isCurrent :: Manifest -> Bool
    isCurrent = currentManifest digest hashes

    current :: Map SourcePath [(FilePath, Manifest)]
    current = Map.fromListWith (<>) [(file, [entry]) | (file, entry@(_, manifest)) <- decoded, isCurrent manifest]

    stale :: Map SourcePath [FilePath]
    stale = Map.fromListWith (<>) [(file, [path]) | (file, (path, manifest)) <- decoded, not (isCurrent manifest)]

    unitOutcomes :: SourcePath -> [(FilePath, Manifest)] -> Either CampaignFailure (Map Text Instrumentation)
    unitOutcomes file entries = traverse agree (Map.fromListWith (<>) [(manifestUnit m, [manifestOutcome m]) | (_, m) <- entries])
      where
        agree outcomes = case nub outcomes of
            [Instrumented result] -> Right result
            [InternalError detail] -> Left (ModuleInternalError file detail)
            _ -> Left (DisagreeingManifests file (sort (map fst entries)))

    -- Adds a record with its file under its id, where an equal entry counts once and a different one conflicts.
    withRecord :: Map MutantId (SourcePath, MutantRecord) -> (MutantId, (SourcePath, MutantRecord)) -> Either CampaignFailure (Map MutantId (SourcePath, MutantRecord))
    withRecord byId (mutant, entry) = case Map.lookup mutant byId of
        Nothing -> Right (Map.insert mutant entry byId)
        Just existing
            | existing == entry -> Right byId
            | otherwise -> Left (ConflictingMutantId mutant)

-- | A finished baseline run of a suite, as the adapter observed it.
type BaselineRun :: Type
data BaselineRun = BaselineRun
    { baselineEnding :: ProcessEnding
    , baselineTracedNames :: [FilePath]
    -- ^ The names in the run's trace directory, in any order.
    , baselineOutput :: BaselineOutputPaths
    -- ^ The files that hold the run's standard output and standard error.
    }
    deriving stock (Eq, Show)

{- | The suites that reached each mutant in the baseline, given the campaign's mutant ids and each suite's baseline run by the suite's id.
Each baseline comes beside a value of the caller's.
A baseline that didn't exit with status 0 fails with @BaselineFailedIn@, the suite, its ending, and the files of its output, so a reader finds what the suite printed.
A traced name that isn't the id of a mutant of the campaign, in 16 lowercase hexadecimal digits, fails with @UnknownTracedMutant@.
Every suite's ending counts before any traced name, so a failed baseline wins over an unknown name in another suite.
A suite's names count in ascending order, so the order of a directory's listing never decides the failure.
The result maps every mutant id to the suites that reached it, each with the value that the caller gave beside its baseline.
A mutant without a reaching suite maps to the empty map.
The caller thus never looks a reaching suite up again.
-}
baselineReach :: forall suite. Set MutantId -> Map Text (BaselineRun, suite) -> Either CampaignFailure (Map MutantId (Map Text suite))
baselineReach mutants runsWithValues = do
    traverse_ (\(suite, run) -> requireBaselineSuccess suite (baselineEnding run) (baselineOutput run)) (Map.toAscList runs)
    traced <- Map.traverseWithKey (\suite run -> Set.fromList <$> traverse (tracedMutant suite) (sort (baselineTracedNames run))) runs
    Right (Map.fromSet (\mutant -> Map.map snd (Map.restrictKeys runsWithValues (Map.keysSet (Map.filter (Set.member mutant) traced)))) mutants)
  where
    runs :: Map Text BaselineRun
    runs = Map.map fst runsWithValues

    tracedMutant :: Text -> FilePath -> Either CampaignFailure MutantId
    tracedMutant suite name = case parseMutantId (Text.pack name) of
        Right mutant | mutant `Set.member` mutants -> Right mutant
        _ -> Left (UnknownTracedMutant suite name)

-- | Stop at the failing suite and identify its captured output.
requireBaselineSuccess :: Text -> ProcessEnding -> BaselineOutputPaths -> Either CampaignFailure ()
requireBaselineSuccess suite ending output =
    unless (ending == ExitedWith 0) (Left (BaselineFailedIn suite ending (baselineOutputStandardOutput output) (baselineOutputStandardError output)))

-- | Whether the manifest identifies the requested session and the current contents of a mutable file.
currentManifest :: SessionDigest -> Map SourcePath Digest -> Manifest -> Bool
currentManifest expected hashes manifest =
    manifestSession manifest == expected && Map.lookup (sourceFilePath source) hashes == Just (sourceFileHash source)
  where
    source = manifestSource manifest

{- | The native report of a campaign, given each suite's setup by its id and each mutable file's mutants with their statuses.
A suite's record takes its executable, its working directory, and its changes, and never its resolved environment.
Every file stays in the report, a file without mutants included.
-}
campaignReport :: Map Text SuiteSetup -> Map SourcePath [(MutantRecord, MutantStatus)] -> Report
campaignReport setups files = Report (record <$> setups) (map (uncurry ReportedMutant) <$> files)
  where
    record :: SuiteSetup -> SuiteRecord
    record setup = SuiteRecord (setupExecutable setup) (setupWorkingDirectory setup) (setupChanges setup)
