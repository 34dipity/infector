{-# LANGUAGE OverloadedStrings #-}

-- | The manifest encoder: the golden manifest, string escaping, both outcomes of a module, and the order of collections.
module ManifestTests (manifestTests) where

import ContractFiles (readContractFile)
import Data.Aeson (Key, Object, Value, eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import GoldenKeys (
    GoldenKey (goldenOperator, goldenOriginal, goldenReplacement, goldenSpan, goldenVariant),
    emptiedStringLiteral,
    plusToMinus,
 )
import Infector.Protocol.Digest (Digest, digestOf)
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
        LiteralWitnessUnrecognized,
        NoBindingId,
        ReplacementNotInScope,
        TypeMismatch
    ),
    SkipReason (ArrowNotation, GeneratedCode, SpliceOutput, StaticForm, TemplateQuote, UnexpandedDo),
    SkippedRegion (SkippedRegion, regionReason, regionSpan),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    encodeManifest,
    mutantRecordId,
    rejectedCandidateId,
 )
import Infector.Protocol.MutantIdentity (SourceSpan, parseOperatorId, parseSourcePath, sourceSpan)
import Infector.Protocol.Session (sessionDigest)
import ManifestProperties (manifestProperties)
import SessionTests (goldenSessionBytes)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

manifestTests :: TestTree
manifestTests =
    testGroup
        "manifest"
        [ testCase "encodes the representative manifest as fixtures/contract/manifest.json byte for byte" $ do
            expected <- readContractFile "manifest.json"
            manifest <- representativeManifest
            encodeManifest manifest @?= expected
        , testCase "uses the same replay ID for accepted and refused qualified source edits" $ do
            path <- valid (parseSourcePath "Example.hs")
            let bounds :: (Int, Int, Int, Int)
                bounds = (1, 1, 1, 6)
            accepted <- mutantAt (bounds, "arithmetic-operator", "plus-to-minus", "(P.+)", "(P.-)")
            refused <- candidateAt (bounds, "arithmetic-operator", "plus-to-minus", "(P.+)", Just "(P.-)", ReplacementNotInScope)
            rejectedCandidateId path refused @?= Just (mutantRecordId path accepted)
        , escapingTests
        , outcomeTests
        , orderingTests
        , manifestProperties
        ]

outcomeTests :: TestTree
outcomeTests =
    testGroup
        "outcome"
        [ testCase "encodes an instrumented module without candidates with empty arrays" $ do
            manifest <- emptyModule
            encodeManifest manifest @?= instrumentedJson "layout-0.1.0.0-inplace"
        , testCase "encodes an internal error with its escaped detail and without any collection" $ do
            manifest <- emptyModule
            encodeManifest manifest{manifestOutcome = InternalError "exception: \"boom\"\n"}
                @?= internalErrorJson "exception: \\\"boom\\\"\\n"
        , testCase "keeps the detail key of an internal error whose rendered exception is empty" $ do
            manifest <- emptyModule
            encodeManifest manifest{manifestOutcome = InternalError ""} @?= internalErrorJson ""
        ]

orderingTests :: TestTree
orderingTests =
    testGroup
        "ordering"
        [ testCase "orders mutants by start line and column, operator, variant, end line and column, original, and replacement" $ do
            mutants <-
                traverse
                    mutantAt
                    [ ((9, 1, 9, 2), "arithmetic-operator", "plus-to-minus", "+", "-")
                    , ((10, 2, 10, 3), "arithmetic-operator", "minus-to-plus", "-", "+")
                    , ((7, 3, 7, 10), "operand-selection", "right-operand", "a `f` b", "b")
                    , ((3, 5, 3, 12), "condition-negation", "", "n > 0", "not (n > 0)")
                    , ((3, 7, 3, 8), "comparison-negation", "greater-to-less-equal", ">", "<=")
                    , ((1, 20, 1, 21), "integer-literal", "zero-to-one", "0", "1")
                    , ((3, 5, 3, 18), "condition-negation", "", "n > 0 && ok", "not (n > 0 && ok)")
                    , ((7, 3, 7, 10), "operand-selection", "left-operand", "a `f` b", "a")
                    , ((3, 7, 3, 8), "comparison-boundary", "greater-to-greater-equal", ">", ">=")
                    ]
            manifest <- emptyModule
            mutantOrder (encodeManifest manifest{manifestOutcome = Instrumented noCandidates{instrumentationMutants = mutants}})
                @?= Right
                    [ (1, 20, "integer-literal", "zero-to-one", 1, 21)
                    , (3, 5, "condition-negation", "", 3, 12)
                    , (3, 5, "condition-negation", "", 3, 18)
                    , (3, 7, "comparison-boundary", "greater-to-greater-equal", 3, 8)
                    , (3, 7, "comparison-negation", "greater-to-less-equal", 3, 8)
                    , (7, 3, "operand-selection", "left-operand", 7, 10)
                    , (7, 3, "operand-selection", "right-operand", 7, 10)
                    , (9, 1, "arithmetic-operator", "plus-to-minus", 9, 2)
                    , (10, 2, "arithmetic-operator", "minus-to-plus", 10, 3)
                    ]
        , testCase "orders rejected candidates like mutants, then an absent replacement first, then the reason code" $ do
            rejected <-
                traverse
                    candidateAt
                    [ ((4, 2, 4, 4), "boolean-connective", "and-to-or", "&&", Just "||", ReplacementNotInScope)
                    , ((11, 1, 11, 2), "arithmetic-operator", "plus-to-minus", "+", Just "-", TypeMismatch)
                    , ((4, 2, 4, 4), "boolean-connective", "and-to-or", "&&", Nothing, NoBindingId)
                    , ((2, 8, 2, 9), "arithmetic-operator", "plus-to-minus", "+", Just "-", DesugarDiagnostic)
                    , ((4, 2, 4, 4), "boolean-connective", "and-to-or", "&&", Just "||", CoreLint)
                    ]
            manifest <- emptyModule
            rejectedOrder (encodeManifest manifest{manifestOutcome = Instrumented noCandidates{instrumentationRejected = rejected}})
                @?= Right
                    [ (2, 8, "arithmetic-operator", Just "-", "desugar-diagnostic")
                    , (4, 2, "boolean-connective", Nothing, "no-binding-id")
                    , (4, 2, "boolean-connective", Just "||", "core-lint")
                    , (4, 2, "boolean-connective", Just "||", "replacement-not-in-scope")
                    , (11, 1, "arithmetic-operator", Just "-", "type-mismatch")
                    ]
        , testCase "orders skipped regions by start line and column, end line and column, and reason code" $ do
            skipped <-
                traverse
                    regionAt
                    [ ((12, 1, 14, 2), SpliceOutput)
                    , ((3, 1, 5, 4), TemplateQuote)
                    , ((3, 1, 3, 9), StaticForm)
                    , ((3, 1, 3, 9), ArrowNotation)
                    , ((3, 1, 3, 9), GeneratedCode)
                    , ((3, 1, 3, 9), UnexpandedDo)
                    ]
            manifest <- emptyModule
            regionOrder (encodeManifest manifest{manifestOutcome = Instrumented noCandidates{instrumentationSkippedRegions = skipped}})
                @?= Right
                    [ (3, 1, 3, 9, "applicative-do")
                    , (3, 1, 3, 9, "arrow")
                    , (3, 1, 3, 9, "generated")
                    , (3, 1, 3, 9, "static")
                    , (3, 1, 5, 4, "quote")
                    , (12, 1, 14, 2, "splice")
                    ]
        ]

-- | A mutant at a span with a given operator, variant, original text, and replacement text.
mutantAt :: ((Int, Int, Int, Int), Text, Text, Text, Text) -> IO MutantRecord
mutantAt (siteBounds, operatorText, variant, original, replacement) = do
    operator <- valid (parseOperatorId operatorText)
    siteSpan <- spanOf siteBounds
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = variant
            , mutantSpan = siteSpan
            , mutantOriginal = original
            , mutantReplacement = replacement
            , mutantDeclarationPath = "layout" :| []
            , mutantOccurrences = 1
            , mutantBoundaryOperand = Nothing
            }

-- | A rejected candidate with an empty detail.
candidateAt :: ((Int, Int, Int, Int), Text, Text, Text, Maybe Text, RejectionReason) -> IO RejectedCandidate
candidateAt (siteBounds, operatorText, variant, original, replacement, reason) = do
    operator <- valid (parseOperatorId operatorText)
    siteSpan <- spanOf siteBounds
    pure
        RejectedCandidate
            { candidateOperator = operator
            , candidateVariant = variant
            , candidateSpan = siteSpan
            , candidateOriginal = original
            , candidateReplacement = replacement
            , candidateReason = reason
            , candidateDetail = ""
            }

regionAt :: ((Int, Int, Int, Int), SkipReason) -> IO SkippedRegion
regionAt (regionBounds, reason) = do
    region <- spanOf regionBounds
    pure SkippedRegion{regionSpan = region, regionReason = reason}

-- | The start, operator, variant, and end of each encoded mutant in order, read with aeson.
mutantOrder :: ByteString -> Either String [(Int, Int, Text, Text, Int, Int)]
mutantOrder = collection "mutants" $ \mutant -> do
    (startLine, startColumn, endLine, endColumn) <- mutant .: "span" >>= spanBounds
    (startLine,startColumn,,,endLine,endColumn) <$> mutant .: "operator" <*> mutant .: "variant"

-- | The start, operator, replacement, and reason of each encoded rejected candidate in order, read with aeson.
rejectedOrder :: ByteString -> Either String [(Int, Int, Text, Maybe Text, Text)]
rejectedOrder = collection "rejected" $ \candidate -> do
    (startLine, startColumn, _, _) <- candidate .: "span" >>= spanBounds
    (startLine,startColumn,,,) <$> candidate .: "operator" <*> candidate .:? "replacement" <*> candidate .: "reason"

-- | The span and reason of each encoded skipped region in order, read with aeson.
regionOrder :: ByteString -> Either String [(Int, Int, Int, Int, Text)]
regionOrder = collection "skipped-regions" $ \region -> do
    (startLine, startColumn, endLine, endColumn) <- region .: "span" >>= spanBounds
    (startLine,startColumn,endLine,endColumn,) <$> region .: "reason"

collection :: Key -> (Object -> Parser a) -> ByteString -> Either String [a]
collection key member bytes = do
    value <- eitherDecodeStrict bytes
    parseEither (withObject "manifest" (\manifest -> manifest .: key >>= traverse (withObject "member" member))) value

spanBounds :: Value -> Parser (Int, Int, Int, Int)
spanBounds = withObject "span" $ \spanObject ->
    (,,,)
        <$> spanObject .: "start-line"
        <*> spanObject .: "start-column"
        <*> spanObject .: "end-line"
        <*> spanObject .: "end-column"

escapingTests :: TestTree
escapingTests =
    testGroup
        "string escaping"
        ( map
            escapes
            [ ("a quotation mark", "say \"hi\"", "say \\\"hi\\\"")
            , ("a backslash", "C:\\dir", "C:\\\\dir")
            , ("a line feed as \\n", "one\ntwo", "one\\ntwo")
            , ("a carriage return as \\r", "one\rtwo", "one\\rtwo")
            , ("a tab as \\t", "one\ttwo", "one\\ttwo")
            , ("a backspace as \\b", "one\btwo", "one\\btwo")
            , ("a form feed as \\f", "one\ftwo", "one\\ftwo")
            , ("U+0000 as \\u0000", "one\NULtwo", "one\\u0000two")
            , ("U+0001 as \\u0001", "one\SOHtwo", "one\\u0001two")
            , ("U+001B with lowercase hexadecimal digits", "one\ESCtwo", "one\\u001btwo")
            , ("U+001F, the last control character", "one\UStwo", "one\\u001ftwo")
            ]
            <> map
                keeps
                [ ("a space", "one two")
                , ("a solidus", "src/Layout.hs")
                , ("U+007F", "one\DELtwo")
                , ("non-ASCII letters", "Größe")
                , ("a character outside the Basic Multilingual Plane", "smile \x1F600")
                , ("U+2028", "one\x2028two")
                ]
        )
  where
    escapes :: (String, Text, Text) -> TestTree
    escapes (description, text, escaped) =
        testCase ("escapes " <> description) $ do
            manifest <- emptyModule
            encodeManifest manifest{manifestUnit = text} @?= instrumentedJson escaped

    keeps :: (String, Text) -> TestTree
    keeps (description, text) =
        testCase ("keeps " <> description <> " unescaped") $ do
            manifest <- emptyModule
            encodeManifest manifest{manifestUnit = text} @?= instrumentedJson text

noCandidates :: Instrumentation
noCandidates = Instrumentation{instrumentationMutants = [], instrumentationRejected = [], instrumentationSkippedRegions = []}

-- | The digest of the bytes @plugin sources@, which md5 prints as @19d7ec1eb571f50ae93dd6de43e1f90a@.
pluginBuildDigest :: Digest
pluginBuildDigest = digestOf "plugin sources"

-- | An instrumented module without candidates, whose unit the escaping tests replace.
emptyModule :: IO Manifest
emptyModule = do
    session <- sessionDigest <$> goldenSessionBytes
    path <- valid (parseSourcePath "src/Layout/Empty.hs")
    pure
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = "0", pluginBuild = pluginBuildDigest}
            , manifestSession = session
            , manifestUnit = "layout-0.1.0.0-inplace"
            , manifestModule = "Layout.Empty"
            , -- md5 prints 5c79cd37f82b1b9e0f8f30b64fe7477e for these bytes.
              manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = digestOf "module Layout.Empty where\n"}
            , manifestOutcome = Instrumented noCandidates
            }

-- | The lines that both outcomes of 'emptyModule' start with, written by hand, with the unit as it appears between the quotation marks.
emptyModuleHeader :: Text -> [Text]
emptyModuleHeader unit =
    [ "{"
    , "  \"schema\": 1,"
    , "  \"plugin\": {"
    , "    \"version\": \"0\","
    , "    \"build\": \"19d7ec1eb571f50a\""
    , "  },"
    , "  \"session\": \"800ecb77ff2d1b1b\","
    , "  \"unit\": \"" <> unit <> "\","
    , "  \"module\": \"Layout.Empty\","
    , "  \"source\": {"
    , "    \"path\": \"src/Layout/Empty.hs\","
    , "    \"hash\": \"5c79cd37f82b1b9e\""
    , "  },"
    ]

-- | The encoding of 'emptyModule' with the unit as it appears between the quotation marks.
instrumentedJson :: Text -> ByteString
instrumentedJson unit =
    encodeUtf8 . Text.unlines $
        emptyModuleHeader unit
            <> [ "  \"status\": \"instrumented\","
               , "  \"mutants\": [],"
               , "  \"rejected\": [],"
               , "  \"skipped-regions\": []"
               , "}"
               ]

-- | The encoding of 'emptyModule' after an internal error, with the detail as it appears between the quotation marks.
internalErrorJson :: Text -> ByteString
internalErrorJson detail =
    encodeUtf8 . Text.unlines $
        emptyModuleHeader "layout-0.1.0.0-inplace"
            <> [ "  \"status\": \"internal-error\","
               , "  \"detail\": \"" <> detail <> "\""
               , "}"
               ]

{- | Two mutants, one rejected candidate with its replacement and one without, and one skipped region, each collection given out of order.
The mutants are two golden keys, so their ids in the golden manifest are the ids that md5 computed.
-}
representativeManifest :: IO Manifest
representativeManifest = do
    session <- sessionDigest <$> goldenSessionBytes
    path <- valid (parseSourcePath "src/Layout.hs")
    plus <- mutantOf plusToMinus ("rowWidth" :| []) 1
    literal <- mutantOf emptiedStringLiteral ("caption" :| ["label"]) 2
    boundarySpan <- spanOf (12, 20, 12, 21)
    boundaryOperator <- valid (parseOperatorId "comparison-boundary")
    zeroSpan <- spanOf (14, 9, 14, 10)
    zeroOperator <- valid (parseOperatorId "integer-literal")
    spliceSpan <- spanOf (20, 1, 22, 3)
    pure
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = "0", pluginBuild = pluginBuildDigest}
            , manifestSession = session
            , manifestUnit = "layout-0.1.0.0-inplace"
            , manifestModule = "Layout"
            , -- md5 prints 9a033cd03a7ef49c67d8a7fc05b63832 for these bytes.
              manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = digestOf "module Layout where\n"}
            , manifestOutcome =
                Instrumented
                    Instrumentation
                        { instrumentationMutants = [literal, plus]
                        , instrumentationRejected =
                            [ RejectedCandidate
                                { candidateOperator = zeroOperator
                                , candidateVariant = "zero-to-one"
                                , candidateSpan = zeroSpan
                                , candidateOriginal = "0"
                                , candidateReplacement = Nothing
                                , candidateReason = LiteralWitnessUnrecognized
                                , candidateDetail = ""
                                }
                            , RejectedCandidate
                                { candidateOperator = boundaryOperator
                                , candidateVariant = "less-to-less-equal"
                                , candidateSpan = boundarySpan
                                , candidateOriginal = "<"
                                , candidateReplacement = Just "<="
                                , candidateReason = CoreLint
                                , candidateDetail = "Core Lint failed: ‘(<=)’ has the wrong dictionary\n\tat \ESC[1msrc/Layout.hs:12:20\ESC[0m"
                                }
                            ]
                        , instrumentationSkippedRegions = [SkippedRegion{regionSpan = spliceSpan, regionReason = SpliceOutput}]
                        }
            }

-- | The mutant of a golden key whose path is @src/Layout.hs@, with its declaration path and its occurrence count.
mutantOf :: GoldenKey -> NonEmpty Text -> Int -> IO MutantRecord
mutantOf golden declarationPath occurrences = do
    operator <- valid (parseOperatorId (goldenOperator golden))
    keySpan <- spanOf (goldenSpan golden)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = goldenVariant golden
            , mutantSpan = keySpan
            , mutantOriginal = goldenOriginal golden
            , mutantReplacement = goldenReplacement golden
            , mutantDeclarationPath = declarationPath
            , mutantOccurrences = occurrences
            , mutantBoundaryOperand = Nothing
            }

spanOf :: (Int, Int, Int, Int) -> IO SourceSpan
spanOf (startLine, startColumn, endLine, endColumn) = valid (sourceSpan startLine startColumn endLine endColumn)

valid :: (Show rejection) => Either rejection a -> IO a
valid = either (\rejection -> assertFailure ("a manifest fixture holds a rejected field: " <> show rejection)) pure
