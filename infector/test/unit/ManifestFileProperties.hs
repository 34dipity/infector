{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Round trips of the manifest reader through the encodings of generated manifests.
The encoder sorts each collection, while the equality of manifests compares collections in their order.
One property compares encodings, with collections in any order and often tied on their first fields.
The other generates collections in which each start line exceeds the one before, so the encoder keeps their order, and compares the manifests themselves.
-}
module ManifestFileProperties (
    manifestFileProperties,
    genInstrumented,
    crowded,
    genRawMutant,
    buildMutant,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Generators (buildOperator, buildSourcePath, buildSpan, genKebabCase, genSourcePath, genSpanBounds, genText, genVariant)
import Hedgehog (Gen, PropertyT, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (
    IgnoreDirective (IgnoreDirective),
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
    RejectionReason,
    SkipReason,
    SkippedRegion (SkippedRegion, regionReason, regionSpan),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    encodeManifest,
    mutantRecordId,
    withIgnoreDirectives,
 )
import Infector.Protocol.Session (sessionDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Hedgehog (testProperty)

manifestFileProperties :: TestTree
manifestFileProperties =
    testGroup
        "round trip"
        [ testProperty "reads the encoding of every generated manifest as a manifest with the same encoding" $ property $ do
            manifest <- genManifest crowded
            let bytes = encodeManifest manifest
            decoded <- evalEither (decodeManifest bytes)
            encodeManifest decoded === bytes
        , testProperty "reads the encoding of every generated manifest whose collections the encoder keeps in order as that manifest" $ property $ do
            manifest <- genManifest ascending
            decodeManifest (encodeManifest manifest) === Right manifest
        ]

-- | A manifest with generated header fields and a generated outcome, whose collections take their spans from the placement.
genManifest :: (forall element. Gen element -> Gen [((Int, Int, Int, Int), element)]) -> PropertyT IO Manifest
genManifest placement = do
    session <- sessionDigest . encodeUtf8 <$> forAll genText
    version <- forAll genText
    build <- digestOf . encodeUtf8 <$> forAll genText
    unit <- forAll genText
    moduleName <- forAll genText
    path <- buildSourcePath =<< forAll genSourcePath
    hash <- digestOf . encodeUtf8 <$> forAll genText
    instrumented <- forAll Gen.bool
    outcome <-
        if instrumented
            then genInstrumented placement
            else InternalError <$> forAll genText
    let keys = case outcome of
            Instrumented result -> map (mutantRecordId path) (instrumentationMutants result)
            InternalError _ -> []
        directive (bounds, (reason, identifiers)) = IgnoreDirective <$> buildSpan bounds <*> pure reason <*> pure (Set.fromList identifiers)
    directives <- traverse directive =<< forAll (placement ((,) <$> genText <*> Gen.subsequence keys))
    pure
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = version, pluginBuild = build}
            , manifestSession = session
            , manifestUnit = unit
            , manifestModule = moduleName
            , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = hash}
            , manifestOutcome = withIgnoreDirectives directives outcome
            }

genInstrumented :: (forall element. Gen element -> Gen [((Int, Int, Int, Int), element)]) -> PropertyT IO ModuleOutcome
genInstrumented placement = do
    mutants <- traverse buildMutant =<< forAll (placement genRawMutant)
    rejected <- traverse buildCandidate =<< forAll (placement genRawCandidate)
    regions <- traverse buildRegion =<< forAll (placement Gen.enumBounded)
    pure (Instrumented Instrumentation{instrumentationMutants = mutants, instrumentationRejected = rejected, instrumentationSkippedRegions = regions})

-- | Up to eight elements, two in three of them with spans from a small pool, so they often tie on their first fields and the later fields decide their order.
crowded :: Gen element -> Gen [((Int, Int, Int, Int), element)]
crowded genElement = Gen.list (Range.linear 0 8) ((,) <$> crowdedBounds <*> genElement)
  where
    crowdedBounds :: Gen (Int, Int, Int, Int)
    crowdedBounds =
        Gen.frequency
            [ (1, genSpanBounds)
            , (2, Gen.element [(1, 1, 1, 2), (1, 1, 1, 5), (1, 1, 2, 1), (1, 3, 1, 4), (2, 1, 2, 2), (1, 1, maxBound, maxBound), (maxBound, 1, maxBound, 1)])
            ]

-- | Up to eight elements in which each start line exceeds the one before, so the encoder writes them in the order given.
ascending :: Gen element -> Gen [((Int, Int, Int, Int), element)]
ascending genElement = do
    elements <- Gen.list (Range.linear 0 8) ((,,) <$> Gen.int (Range.linear 1 50) <*> genSpanBounds <*> genElement)
    pure (zipWith placed (scanl1 (+) [gap | (gap, _, _) <- elements]) elements)
  where
    placed :: Int -> (Int, (Int, Int, Int, Int), element) -> ((Int, Int, Int, Int), element)
    placed startLine (_, (oldStartLine, startColumn, endLine, endColumn), element) =
        ((startLine, startColumn, endLine - oldStartLine + startLine, endColumn), element)

-- | The raw fields of a mutant apart from its span.
type RawMutant :: Type
data RawMutant = RawMutant
    { rawMutantOperator :: Text
    , rawMutantVariant :: Text
    , rawMutantOriginal :: Text
    , rawMutantReplacement :: Text
    , rawMutantDeclarationPath :: NonEmpty Text
    , rawMutantOccurrences :: Int
    }
    deriving stock (Show)

-- | The raw fields of a rejected candidate apart from its span.
type RawCandidate :: Type
data RawCandidate = RawCandidate
    { rawCandidateOperator :: Text
    , rawCandidateVariant :: Text
    , rawCandidateOriginal :: Text
    , rawCandidateReplacement :: Maybe Text
    , rawCandidateReason :: RejectionReason
    , rawCandidateDetail :: Text
    }
    deriving stock (Show)

-- | A mutant whose occurrence count is small in four cases of five and any integer otherwise, since the encoder writes every one.
genRawMutant :: Gen RawMutant
genRawMutant =
    RawMutant
        <$> crowdedOperator
        <*> crowdedVariant
        <*> crowdedText
        <*> crowdedText
        <*> Gen.nonEmpty (Range.linear 1 3) genText
        <*> Gen.frequency [(4, Gen.int (Range.linear 1 5)), (1, Gen.int Range.constantBounded)]

genRawCandidate :: Gen RawCandidate
genRawCandidate =
    RawCandidate
        <$> crowdedOperator
        <*> crowdedVariant
        <*> crowdedText
        <*> Gen.maybe crowdedText
        <*> Gen.enumBounded
        <*> crowdedText

crowdedOperator :: Gen Text
crowdedOperator = Gen.frequency [(1, genKebabCase), (2, Gen.element ["arithmetic-operator", "comparison-boundary", "integer-literal"])]

crowdedVariant :: Gen Text
crowdedVariant = Gen.frequency [(1, genVariant), (2, Gen.element ["", "a", "b"])]

crowdedText :: Gen Text
crowdedText = Gen.frequency [(1, genText), (2, Gen.element ["", "+", "-", "0"])]

buildMutant :: ((Int, Int, Int, Int), RawMutant) -> PropertyT IO MutantRecord
buildMutant (bounds, raw) = do
    operator <- buildOperator (rawMutantOperator raw)
    siteSpan <- buildSpan bounds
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

buildCandidate :: ((Int, Int, Int, Int), RawCandidate) -> PropertyT IO RejectedCandidate
buildCandidate (bounds, raw) = do
    operator <- buildOperator (rawCandidateOperator raw)
    siteSpan <- buildSpan bounds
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
buildRegion (bounds, reason) = do
    region <- buildSpan bounds
    pure SkippedRegion{regionSpan = region, regionReason = reason}
