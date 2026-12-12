{-# LANGUAGE OverloadedStrings #-}

{- | Properties of the report's encoding over generated reports.
The oracle builds the expected JSON value with aeson from the report's fields and its own rules.
It shares no code with the encoder apart from the mutant id.
aeson's objects ignore the order of members, so the order of members has tests of its own on the bytes.
-}
module ReportProperties (reportProperties) where

import CompositionExamples (genComposition)
import Data.Aeson (Value (Array, Object, String), eitherDecodeStrict, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (for)
import Generators (buildSourcePath, genSourcePath, genText)
import Hedgehog (Gen, PropertyT, cover, evalEither, evalMaybe, failure, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.EnvironmentChange (SearchPathItem (AddedSegment, InheritedSegment, InheritedValue), VariableChange (ComposedOf, Removed, SetTo), compositionItems)
import Infector.Core.Report (
    Report (Report, reportFiles, reportSuites),
    ReportedMutant (ReportedMutant, reportedRecord, reportedStatus),
    SuiteRecord (SuiteRecord, suiteEnvironment, suiteExecutable, suiteWorkingDirectory),
    encodeReport,
 )
import Infector.Core.Result (MutantStatus (Duplicate, Equivalent, Ignored, Killed, NotActivated, NotReached, OutputLimit, Pending, Survived, Timeout), renderMutantStatus)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (
    Instrumentation (instrumentationMutants),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented, InternalError),
    MutantRecord (mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantVariant),
    PluginIdentity (PluginIdentity, pluginBuild, pluginVersion),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    encodeManifest,
    mutantRecordId,
 )
import Infector.Protocol.MutantIdentity (
    SourcePath,
    SourceSpan,
    renderMutantId,
    renderOperatorId,
    renderSourcePath,
    spanEndColumn,
    spanEndLine,
    spanStartColumn,
    spanStartLine,
 )
import Infector.Protocol.Session (sessionDigest)
import ManifestFileProperties (buildMutant, crowded, genInstrumented, genRawMutant)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

reportProperties :: TestTree
reportProperties =
    testGroup
        "report properties"
        [ testProperty "encodes every generated report as JSON whose members hold the report's values and its derived summary" $ property $ do
            report <- genReport
            decoded <- evalEither (eitherDecodeStrict (encodeReport report))
            decoded === expectedValue report
        , testProperty "gives each mutant of a file the six key members of the mutant at its place in the manifest's encoding" $ property $ do
            path <- buildSourcePath =<< forAll genSourcePath
            outcome <- genInstrumented crowded
            records <- case outcome of
                Instrumented instrumentation -> pure (instrumentationMutants instrumentation)
                InternalError _ -> failure
            statuses <- forAll (Gen.list (Range.singleton (length records)) (Gen.element statusOrder))
            manifest <- evalEither (eitherDecodeStrict (encodeManifest (manifestOf path outcome)))
            encoded <- evalEither (eitherDecodeStrict (encodeReport Report{reportSuites = Map.empty, reportFiles = Map.singleton path (zipWith ReportedMutant records statuses)}))
            fromManifest <- evalMaybe (manifestMutants manifest)
            fromReport <- evalMaybe (reportMutants encoded)
            fromReport === fromManifest
        , testProperty "names the summary's counters exactly by the rendered statuses, beside exit-code" $ property $ do
            report <- genReport
            decoded <- evalEither (eitherDecodeStrict (encodeReport report))
            names <- evalMaybe (summaryNames decoded)
            names === Set.fromList ("score" : "exit-code" : map renderMutantStatus statusOrder)
        , testProperty "lists in each member of a suite's environment exactly the names whose change that member holds" $ property $ do
            report <- genReport
            cover 10 "a suite changes variables in all three ways" (any (changesInAllWays . suiteEnvironment) (reportSuites report))
            decoded <- evalEither (eitherDecodeStrict (encodeReport report))
            listed <- evalMaybe (environmentNames decoded)
            listed === [(suiteId, namesBy isSet suite, namesBy isComposed suite, Map.keys (Map.filter isRemoved (suiteEnvironment suite))) | (suiteId, suite) <- Map.toAscList (reportSuites report)]
        ]
  where
    -- For each suite, its id, the names in cabal-environment and in cabal-search-paths, and the names in cabal-removed in their order.
    environmentNames :: Value -> Maybe [(Text, Set Text, Set Text, [Text])]
    environmentNames value = do
        Object members <- Just value
        Array suites <- KeyMap.lookup "suites" members
        for (toList suites) $ \suite -> do
            Object fields <- Just suite
            String suiteId <- KeyMap.lookup "id" fields
            Object set <- KeyMap.lookup "cabal-environment" fields
            Object composed <- KeyMap.lookup "cabal-search-paths" fields
            Array removed <- KeyMap.lookup "cabal-removed" fields
            removedNames <- traverse textOf (toList removed)
            pure (suiteId, keyNames set, keyNames composed, removedNames)

    keyNames :: KeyMap.KeyMap Value -> Set Text
    keyNames members = Set.fromList (map Key.toText (KeyMap.keys members))

    textOf :: Value -> Maybe Text
    textOf value = case value of
        String text -> Just text
        _ -> Nothing

    namesBy :: (VariableChange -> Bool) -> SuiteRecord -> Set Text
    namesBy holds suite = Map.keysSet (Map.filter holds (suiteEnvironment suite))

    changesInAllWays :: Map Text VariableChange -> Bool
    changesInAllWays environment = all (`any` environment) [isSet, isComposed, isRemoved]

    isSet :: VariableChange -> Bool
    isSet change = case change of
        SetTo _ -> True
        _ -> False

    isComposed :: VariableChange -> Bool
    isComposed change = case change of
        ComposedOf _ -> True
        _ -> False

    isRemoved :: VariableChange -> Bool
    isRemoved change = case change of
        Removed -> True
        _ -> False

    summaryNames :: Value -> Maybe (Set Text)
    summaryNames value = do
        Object members <- Just value
        Object summary <- KeyMap.lookup "summary" members
        pure (Set.fromList (map Key.toText (KeyMap.keys summary)))

    -- A manifest of the module at this path with this outcome.
    manifestOf :: SourcePath -> ModuleOutcome -> Manifest
    manifestOf path outcome =
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = "0", pluginBuild = digestOf "plugin"}
            , manifestSession = sessionDigest "session"
            , manifestUnit = "layout-0.1.0.0-inplace"
            , manifestModule = "Layout"
            , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = digestOf "source"}
            , manifestOutcome = outcome
            }

    manifestMutants :: Value -> Maybe [Value]
    manifestMutants value = do
        Object members <- Just value
        Array mutants <- KeyMap.lookup "mutants" members
        pure (map keyMembers (toList mutants))

    reportMutants :: Value -> Maybe [Value]
    reportMutants value = do
        Object members <- Just value
        Array files <- KeyMap.lookup "files" members
        [Object file] <- Just (toList files)
        Array mutants <- KeyMap.lookup "mutants" file
        pure (map keyMembers (toList mutants))

    -- The members of a mutant's id and key fields, without any other member.
    keyMembers :: Value -> Value
    keyMembers value = case value of
        Object members -> Object (KeyMap.filterWithKey (\key _ -> key `elem` ["id", "operator", "variant", "span", "original", "replacement"]) members)
        other -> other

-- | Up to three suites and up to three files, each file with up to eight mutants that often tie on their first fields.
genReport :: PropertyT IO Report
genReport = do
    suites <- forAll (Gen.map (Range.linear 0 3) ((,) <$> genText <*> genSuiteRecord))
    paths <- traverse buildSourcePath =<< forAll (Gen.list (Range.linear 0 3) genSourcePath)
    files <- for paths $ \path -> do
        records <- traverse buildMutant =<< forAll (crowded genRawMutant)
        statuses <- forAll (Gen.list (Range.singleton (length records)) (Gen.element statusOrder))
        pure (path, zipWith ReportedMutant records statuses)
    pure Report{reportSuites = suites, reportFiles = Map.fromList files}

genSuiteRecord :: Gen SuiteRecord
genSuiteRecord = do
    executable <- genText
    workingDirectory <- genText
    environment <- Gen.map (Range.linear 0 8) ((,) <$> genText <*> genChange)
    pure
        SuiteRecord
            { suiteExecutable = Text.unpack executable
            , suiteWorkingDirectory = Text.unpack workingDirectory
            , suiteEnvironment = environment
            }
  where
    genChange :: Gen VariableChange
    genChange = Gen.choice [SetTo <$> genText, ComposedOf <$> genComposition, pure Removed]

-- | The JSON value that the report's encoding must hold, from the format's rules.
expectedValue :: Report -> Value
expectedValue report =
    object
        [ "format" .= ("infector-report" :: Text)
        , "format-number" .= (2 :: Int)
        , "baseline" .= ("passed" :: Text)
        , "suites" .= [suiteValue suiteId suite | (suiteId, suite) <- Map.toAscList (reportSuites report)]
        , "summary" .= object ([Key.fromText (statusName status) .= length (filter (== status) statuses) | status <- statusOrder] <> ["score" .= object ["numerator" .= length (filter (== Killed) statuses), "denominator" .= length (filter (`elem` [Survived, NotReached, Killed]) statuses)], "exit-code" .= exitCode])
        , "files" .= [object ["path" .= renderSourcePath path, "mutants" .= map (mutantValue path) (sortOn (keyOrder . reportedRecord) mutants), "rejected" .= ([] :: [Value])] | (path, mutants) <- Map.toAscList (reportFiles report)]
        ]
  where
    statuses :: [MutantStatus]
    statuses = map reportedStatus (concat (Map.elems (reportFiles report)))

    exitCode :: Int
    exitCode
        | any (`elem` [Survived, NotReached]) statuses = 1
        | any (`elem` [NotActivated, Timeout, OutputLimit]) statuses = 2
        | otherwise = 0

suiteValue :: Text -> SuiteRecord -> Value
suiteValue suiteId suite =
    object
        [ "id" .= suiteId
        , "executable" .= Text.pack (suiteExecutable suite)
        , "working-directory" .= Text.pack (suiteWorkingDirectory suite)
        , "cabal-environment" .= object [Key.fromText name .= value | (name, SetTo value) <- changes]
        , "cabal-search-paths" .= object [Key.fromText name .= map itemValue (toList (compositionItems items)) | (name, ComposedOf items) <- changes]
        , "cabal-removed" .= [name | (name, Removed) <- changes]
        ]
  where
    changes :: [(Text, VariableChange)]
    changes = Map.toAscList (suiteEnvironment suite)

    itemValue :: SearchPathItem -> Value
    itemValue item = case item of
        AddedSegment segment -> object ["kind" .= ("added" :: Text), "segment" .= segment]
        InheritedSegment index -> object ["kind" .= ("inherited-segment" :: Text), "index" .= index]
        InheritedValue -> object ["kind" .= ("inherited-value" :: Text)]

mutantValue :: SourcePath -> ReportedMutant -> Value
mutantValue path (ReportedMutant record status) =
    object
        [ "id" .= renderMutantId (mutantRecordId path record)
        , "operator" .= renderOperatorId (mutantOperator record)
        , "variant" .= mutantVariant record
        , "span" .= object ["start-line" .= spanStartLine site, "start-column" .= spanStartColumn site, "end-line" .= spanEndLine site, "end-column" .= spanEndColumn site]
        , "original" .= mutantOriginal record
        , "replacement" .= mutantReplacement record
        , "status" .= statusName status
        ]
  where
    site :: SourceSpan
    site = mutantSpan record

-- | The order of a manifest's mutants: start line, start column, operator, variant, end line, end column, original text, and replacement text.
keyOrder :: MutantRecord -> (Int, Int, Text, Text, Int, Int, Text, Text)
keyOrder record =
    ( spanStartLine site
    , spanStartColumn site
    , renderOperatorId (mutantOperator record)
    , mutantVariant record
    , spanEndLine site
    , spanEndColumn site
    , mutantOriginal record
    , mutantReplacement record
    )
  where
    site :: SourceSpan
    site = mutantSpan record

-- | The statuses in the order of the summary.
statusOrder :: [MutantStatus]
statusOrder = [Killed, Survived, NotReached, NotActivated, Timeout, OutputLimit, Ignored, Equivalent]

statusName :: MutantStatus -> Text
statusName status = case status of
    Killed -> "killed"
    Survived -> "survived"
    NotReached -> "not-reached"
    NotActivated -> "not-activated"
    Timeout -> "timeout"
    OutputLimit -> "output-limit"
    Ignored -> "ignored"
    Equivalent -> "equivalent"
    Duplicate -> "duplicate"
    Pending -> "pending"
