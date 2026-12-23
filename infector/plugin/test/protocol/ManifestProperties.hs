{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Properties that parse the encoding of generated manifests with aeson and compare the result with a JSON model of the same manifest.
The model states the key names, the codes, the derived ids, and the order of each collection without the encoder's help.
-}
module ManifestProperties (manifestProperties) where

import Data.Aeson (Value, eitherDecodeStrict, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Generators (buildOperator, buildSourcePath, buildSpan, genKebabCase, genSourcePath, genSpanBounds, genText, genVariant)
import Hedgehog (Gen, Property, PropertyT, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.Digest (digestOf, renderDigest)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation, instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented, InternalError),
    MutantRecord (
        MutantRecord,
        mutantBoundaryOperand,
        mutantDeclarationPath,
        mutantOccurrences,
        mutantOperator,
        mutantOriginal,
        mutantReplacement,
        mutantSpan,
        mutantVariant
    ),
    PluginIdentity (PluginIdentity, pluginBuild, pluginVersion),
    RejectedCandidate (
        RejectedCandidate,
        candidateDetail,
        candidateOperator,
        candidateOriginal,
        candidateReason,
        candidateReplacement,
        candidateSpan,
        candidateVariant
    ),
    RejectionReason (
        CoreLint,
        DesugarDiagnostic,
        ExpansionShapeUnrecognized,
        InsideSplice,
        LiteralWitnessUnrecognized,
        NoBindingId,
        OtherFile,
        PartialOccurrence,
        PatternMatchCoverage,
        ReplacementNotInScope,
        ReplacementReadsDifferently,
        ReplacementShadowed,
        SpanTextMismatch,
        TypeMismatch,
        ValidationException
    ),
    SkipReason (ArrowNotation, GeneratedCode, SpliceOutput, StaticForm, TemplateQuote, UnexpandedDo),
    SkippedRegion (SkippedRegion, regionReason, regionSpan),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    encodeManifest,
 )
import Infector.Protocol.MutantIdentity (
    MutantKey (MutantKey),
    SourcePath,
    SourceSpan,
    mutantIdOf,
    renderMutantId,
    renderOperatorId,
    renderSourcePath,
    spanEndColumn,
    spanEndLine,
    spanStartColumn,
    spanStartLine,
 )
import Infector.Protocol.Session (renderSessionDigest, sessionDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

manifestProperties :: TestTree
manifestProperties =
    testGroup
        "properties"
        [ testProperty "parses the encoding of every generated instrumented module as JSON with the same field values" (parsesAsModel genInstrumented)
        , testProperty "parses the encoding of every generated internal error as JSON with the same field values" (parsesAsModel genInternalError)
        ]

-- | Encodes a manifest with generated header fields and the generated outcome, and parses the encoding with aeson.
parsesAsModel :: PropertyT IO ModuleOutcome -> Property
parsesAsModel genOutcome = property $ do
    session <- sessionDigest . encodeUtf8 <$> forAll genText
    version <- forAll genText
    build <- digestOf . encodeUtf8 <$> forAll genText
    unit <- forAll genText
    moduleName <- forAll genText
    path <- buildSourcePath =<< forAll genSourcePath
    hash <- digestOf . encodeUtf8 <$> forAll genText
    outcome <- genOutcome
    let manifest =
            Manifest
                { manifestPlugin = PluginIdentity{pluginVersion = version, pluginBuild = build}
                , manifestSession = session
                , manifestUnit = unit
                , manifestModule = moduleName
                , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = hash}
                , manifestOutcome = outcome
                }
        bytes = encodeManifest manifest
    ByteString.takeEnd 2 bytes === "}\n"
    decoded <- evalEither (eitherDecodeStrict @Value bytes)
    decoded === model manifest

genInstrumented :: PropertyT IO ModuleOutcome
genInstrumented = do
    mutants <- traverse buildMutant =<< forAll (Gen.list (Range.linear 0 8) genRawMutant)
    rejected <- traverse buildCandidate =<< forAll (Gen.list (Range.linear 0 8) genRawCandidate)
    regions <- traverse buildRegion =<< forAll (Gen.list (Range.linear 0 6) ((,) <$> genCrowdedBounds <*> Gen.enumBounded))
    pure (Instrumented Instrumentation{instrumentationMutants = mutants, instrumentationRejected = rejected, instrumentationSkippedRegions = regions})

genInternalError :: PropertyT IO ModuleOutcome
genInternalError = InternalError <$> forAll genText

-- | The JSON value that the encoding of a manifest must parse as.
model :: Manifest -> Value
model manifest =
    object $
        [ "schema" .= (1 :: Int)
        , "plugin" .= object ["version" .= pluginVersion plugin, "build" .= renderDigest (pluginBuild plugin)]
        , "session" .= renderSessionDigest (manifestSession manifest)
        , "unit" .= manifestUnit manifest
        , "module" .= manifestModule manifest
        , "source" .= object ["path" .= renderSourcePath path, "hash" .= renderDigest (sourceFileHash source)]
        ]
            <> outcomeModel path (manifestOutcome manifest)
  where
    plugin = manifestPlugin manifest
    source = manifestSource manifest
    path = sourceFilePath source

-- | The status and the keys that follow it.
outcomeModel :: SourcePath -> ModuleOutcome -> [Pair]
outcomeModel path outcome = case outcome of
    Instrumented instrumentation ->
        [ "status" .= ("instrumented" :: Text)
        , "mutants" .= map (mutantModel path) (sortOn mutantOrder (instrumentationMutants instrumentation))
        , "rejected" .= map candidateModel (sortOn candidateOrder (instrumentationRejected instrumentation))
        , "skipped-regions" .= map regionModel (sortOn regionOrder (instrumentationSkippedRegions instrumentation))
        ]
    InternalError detail ->
        [ "status" .= ("internal-error" :: Text)
        , "detail" .= detail
        ]

mutantModel :: SourcePath -> MutantRecord -> Value
mutantModel path mutant =
    object
        [ "id" .= renderMutantId (mutantIdOf key)
        , "operator" .= renderOperatorId (mutantOperator mutant)
        , "variant" .= mutantVariant mutant
        , "span" .= spanModel (mutantSpan mutant)
        , "original" .= mutantOriginal mutant
        , "replacement" .= mutantReplacement mutant
        , "declaration-path" .= mutantDeclarationPath mutant
        , "occurrences" .= mutantOccurrences mutant
        ]
  where
    key = MutantKey path (mutantSpan mutant) (mutantOperator mutant) (mutantVariant mutant) (mutantOriginal mutant) (mutantReplacement mutant)

candidateModel :: RejectedCandidate -> Value
candidateModel candidate =
    object $
        [ "operator" .= renderOperatorId (candidateOperator candidate)
        , "variant" .= candidateVariant candidate
        , "span" .= spanModel (candidateSpan candidate)
        , "original" .= candidateOriginal candidate
        ]
            <> ["replacement" .= replacement | Just replacement <- [candidateReplacement candidate]]
            <> ["reason" .= reasonCode (candidateReason candidate), "detail" .= candidateDetail candidate]

regionModel :: SkippedRegion -> Value
regionModel region = object ["span" .= spanModel (regionSpan region), "reason" .= skipCode (regionReason region)]

spanModel :: SourceSpan -> Value
spanModel siteSpan =
    object
        [ "start-line" .= spanStartLine siteSpan
        , "start-column" .= spanStartColumn siteSpan
        , "end-line" .= spanEndLine siteSpan
        , "end-column" .= spanEndColumn siteSpan
        ]

mutantOrder :: MutantRecord -> (Int, Int, Text, Text, Int, Int, Text, Text)
mutantOrder mutant =
    ( spanStartLine siteSpan
    , spanStartColumn siteSpan
    , renderOperatorId (mutantOperator mutant)
    , mutantVariant mutant
    , spanEndLine siteSpan
    , spanEndColumn siteSpan
    , mutantOriginal mutant
    , mutantReplacement mutant
    )
  where
    siteSpan = mutantSpan mutant

candidateOrder :: RejectedCandidate -> (Int, Int, Text, Text, Int, Int, Text, Maybe Text, Text, Text)
candidateOrder candidate =
    ( spanStartLine siteSpan
    , spanStartColumn siteSpan
    , renderOperatorId (candidateOperator candidate)
    , candidateVariant candidate
    , spanEndLine siteSpan
    , spanEndColumn siteSpan
    , candidateOriginal candidate
    , candidateReplacement candidate
    , reasonCode (candidateReason candidate)
    , candidateDetail candidate
    )
  where
    siteSpan = candidateSpan candidate

regionOrder :: SkippedRegion -> (Int, Int, Int, Int, Text)
regionOrder region =
    (spanStartLine siteSpan, spanStartColumn siteSpan, spanEndLine siteSpan, spanEndColumn siteSpan, skipCode (regionReason region))
  where
    siteSpan = regionSpan region

reasonCode :: RejectionReason -> Text
reasonCode reason = case reason of
    ReplacementNotInScope -> "replacement-not-in-scope"
    ReplacementShadowed -> "replacement-shadowed"
    TypeMismatch -> "type-mismatch"
    CoreLint -> "core-lint"
    DesugarDiagnostic -> "desugar-diagnostic"
    InsideSplice -> "inside-splice"
    OtherFile -> "other-file"
    SpanTextMismatch -> "span-text-mismatch"
    LiteralWitnessUnrecognized -> "literal-witness-unrecognized"
    ReplacementReadsDifferently -> "replacement-reads-differently"
    NoBindingId -> "no-binding-id"
    PartialOccurrence -> "partial-occurrence"
    PatternMatchCoverage -> "pattern-match-coverage"
    ExpansionShapeUnrecognized -> "expansion-shape-unrecognized"
    ValidationException -> "validation-exception"

skipCode :: SkipReason -> Text
skipCode reason = case reason of
    SpliceOutput -> "splice"
    TemplateQuote -> "quote"
    StaticForm -> "static"
    ArrowNotation -> "arrow"
    GeneratedCode -> "generated"
    UnexpandedDo -> "applicative-do"

type RawMutant :: Type
data RawMutant = RawMutant
    { rawMutantBounds :: (Int, Int, Int, Int)
    , rawMutantOperator :: Text
    , rawMutantVariant :: Text
    , rawMutantOriginal :: Text
    , rawMutantReplacement :: Text
    , rawMutantDeclarationPath :: NonEmpty Text
    , rawMutantOccurrences :: Int
    }
    deriving stock (Show)

type RawCandidate :: Type
data RawCandidate = RawCandidate
    { rawCandidateBounds :: (Int, Int, Int, Int)
    , rawCandidateOperator :: Text
    , rawCandidateVariant :: Text
    , rawCandidateOriginal :: Text
    , rawCandidateReplacement :: Maybe Text
    , rawCandidateReason :: RejectionReason
    , rawCandidateDetail :: Text
    }
    deriving stock (Show)

genRawMutant :: Gen RawMutant
genRawMutant =
    RawMutant
        <$> genCrowdedBounds
        <*> genCrowdedOperator
        <*> genCrowdedVariant
        <*> genCrowdedText
        <*> genCrowdedText
        <*> Gen.nonEmpty (Range.linear 1 3) genText
        <*> Gen.int (Range.linear 1 5)

genRawCandidate :: Gen RawCandidate
genRawCandidate =
    RawCandidate
        <$> genCrowdedBounds
        <*> genCrowdedOperator
        <*> genCrowdedVariant
        <*> genCrowdedText
        <*> Gen.maybe genCrowdedText
        <*> Gen.enumBounded
        <*> genCrowdedText

-- | Mostly spans from a small pool, so members often tie on their first fields and the later fields decide their order.
genCrowdedBounds :: Gen (Int, Int, Int, Int)
genCrowdedBounds = Gen.frequency [(1, genSpanBounds), (2, Gen.element [(1, 1, 1, 2), (1, 1, 1, 5), (1, 1, 2, 1), (1, 3, 1, 4), (2, 1, 2, 2), (10, 1, 10, 2)])]

genCrowdedOperator :: Gen Text
genCrowdedOperator = Gen.frequency [(1, genKebabCase), (2, Gen.element ["arithmetic-operator", "comparison-boundary", "integer-literal"])]

genCrowdedVariant :: Gen Text
genCrowdedVariant = Gen.frequency [(1, genVariant), (2, Gen.element ["", "a", "b"])]

genCrowdedText :: Gen Text
genCrowdedText = Gen.frequency [(1, genText), (2, Gen.element ["", "+", "-", "0"])]

buildMutant :: RawMutant -> PropertyT IO MutantRecord
buildMutant raw = do
    operator <- buildOperator (rawMutantOperator raw)
    siteSpan <- buildSpan (rawMutantBounds raw)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = rawMutantVariant raw
            , mutantSpan = siteSpan
            , mutantOriginal = rawMutantOriginal raw
            , mutantReplacement = rawMutantReplacement raw
            , mutantDeclarationPath = rawMutantDeclarationPath raw
            , mutantOccurrences = rawMutantOccurrences raw
            , mutantBoundaryOperand = Nothing
            }

buildCandidate :: RawCandidate -> PropertyT IO RejectedCandidate
buildCandidate raw = do
    operator <- buildOperator (rawCandidateOperator raw)
    siteSpan <- buildSpan (rawCandidateBounds raw)
    pure
        RejectedCandidate
            { candidateOperator = operator
            , candidateVariant = rawCandidateVariant raw
            , candidateSpan = siteSpan
            , candidateOriginal = rawCandidateOriginal raw
            , candidateReplacement = rawCandidateReplacement raw
            , candidateReason = rawCandidateReason raw
            , candidateDetail = rawCandidateDetail raw
            }

buildRegion :: ((Int, Int, Int, Int), SkipReason) -> PropertyT IO SkippedRegion
buildRegion (regionBounds, reason) = do
    region <- buildSpan regionBounds
    pure SkippedRegion{regionSpan = region, regionReason = reason}
