{-# LANGUAGE OverloadedStrings #-}

-- | Mutant identity: the validated key fields, the netstring encoding of a key, and the id derived from it.
module MutantIdentityTests (mutantIdentityTests) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Either (isRight)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Generators (buildRawKey, changeField, genRawKey, genText)
import GoldenKeys (
    GoldenKey (goldenDescription, goldenId, goldenNetstrings),
    buildKey,
    goldenKeys,
    negatedCondition,
    plusToMinus,
 )
import Hedgehog (Gen, Property, forAll, property, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.Digest (
    DigestRejection (EmptyDigest, NonHexadecimalCharacter, UppercaseDigit, WrongDigestLength),
 )
import Infector.Protocol.MutantIdentity (
    OperatorIdRejection (EmptyOperatorId, OperatorIdNotKebabCase),
    SourcePathRejection (AbsoluteSourcePath, BackslashInSourcePath, EmptySourcePath),
    SpanRejection (EndBeforeStart, PositionBelowOne),
    encodeNetstrings,
    mutantIdOf,
    mutantKeyFields,
    parseMutantId,
    parseOperatorId,
    parseSourcePath,
    renderMutantId,
    renderOperatorId,
    renderSourcePath,
    sourceSpan,
    spanEndColumn,
    spanEndLine,
    spanStartColumn,
    spanStartLine,
 )
import Infector.Protocol.OperatorCatalog (familyName)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

mutantIdentityTests :: TestTree
mutantIdentityTests =
    testGroup
        "mutant identity"
        [ sourcePathTests
        , sourceSpanTests
        , operatorIdTests
        , keyFieldTests
        , netstringTests
        , goldenIdTests
        , parseMutantIdTests
        , propertyTests
        ]

propertyTests :: TestTree
propertyTests =
    testGroup
        "properties"
        [ testProperty "changing any one key field changes the id, and building the same key twice gives the same id" changedFieldChangesId
        , testCase "encodes [\"ab\", \"c\"] and [\"a\", \"bc\"] differently" $
            let split = encodeNetstrings ["ab", "c"]
                otherSplit = encodeNetstrings ["a", "bc"]
             in assertBool ("both encode as " <> show split) (split /= otherSplit)
        , testProperty "encodes different field lists differently, also when they split the same text differently" differentFieldsDiffer
        , testProperty "lets a reader of the netstring format recover every field list" netstringsReadBack
        , testProperty "reads every text of 16 lowercase hexadecimal digits and renders it unchanged" hexDigitsRoundTrip
        , testProperty "reads the rendering of every id as that id" renderedIdReadsBack
        , testProperty "accepts exactly the texts of 16 lowercase hexadecimal digits" acceptsExactlyHexDigits
        ]

changedFieldChangesId :: Property
changedFieldChangesId = property $ do
    raw <- forAll genRawKey
    field <- forAll Gen.enumBounded
    changed <- forAll (changeField field raw)
    key <- buildRawKey raw
    rebuilt <- buildRawKey raw
    changedKey <- buildRawKey changed
    mutantIdOf rebuilt === mutantIdOf key
    mutantIdOf changedKey /== mutantIdOf key

differentFieldsDiffer :: Property
differentFieldsDiffer = property $ do
    fields <- forAll genFields
    otherFields <- forAll (Gen.filter (/= fields) (Gen.choice [resplit (Text.concat fields), genFields]))
    encodeNetstrings fields /== encodeNetstrings otherFields

netstringsReadBack :: Property
netstringsReadBack = property $ do
    fields <- forAll genFields
    readNetstrings (encodeNetstrings fields) === Just fields

hexDigitsRoundTrip :: Property
hexDigitsRoundTrip = property $ do
    text <- forAll genHexDigits
    (renderMutantId <$> parseMutantId text) === Right text

renderedIdReadsBack :: Property
renderedIdReadsBack = property $ do
    key <- buildRawKey =<< forAll genRawKey
    parseMutantId (renderMutantId (mutantIdOf key)) === Right (mutantIdOf key)

acceptsExactlyHexDigits :: Property
acceptsExactlyHexDigits = property $ do
    text <- forAll (Gen.choice [genHexDigits, nearHexDigits])
    isRight (parseMutantId text) === (Text.length text == 16 && Text.all (`elem` hexDigits) text)
  where
    nearHexDigits :: Gen Text
    nearHexDigits =
        Gen.text
            (Range.linear 0 20)
            (Gen.frequency [(12, Gen.element hexDigits), (1, Gen.element (['A' .. 'G'] <> ['g', ' ', 'é'])), (1, Gen.unicode)])

genFields :: Gen [Text]
genFields = Gen.list (Range.linear 0 6) genText

-- | Another list of fields whose concatenation equals the text, cut at random places, so a plain concatenation could not tell the two apart.
resplit :: Text -> Gen [Text]
resplit text = do
    cuts <- Gen.list (Range.linear 0 6) (Gen.int (Range.constant 0 (Text.length text)))
    let bounds = 0 : sort cuts <> [Text.length text]
    pure (zipWith (\from to -> Text.take (to - from) (Text.drop from text)) bounds (drop 1 bounds))

-- | Reads a concatenation of netstrings back into its fields, knowing only the netstring format.
readNetstrings :: ByteString -> Maybe [Text]
readNetstrings bytes
    | ByteString.null bytes = Just []
    | otherwise = do
        (size, afterSize) <- Char8.readInt bytes
        afterColon <- ByteString.stripPrefix ":" afterSize
        let (field, afterField) = ByteString.splitAt size afterColon
        guard (ByteString.length field == size)
        remaining <- ByteString.stripPrefix "," afterField
        text <- either (const Nothing) Just (decodeUtf8' field)
        (text :) <$> readNetstrings remaining

genHexDigits :: Gen Text
genHexDigits = Gen.text (Range.singleton 16) (Gen.element hexDigits)

hexDigits :: [Char]
hexDigits = ['0' .. '9'] <> ['a' .. 'f']

parseMutantIdTests :: TestTree
parseMutantIdTests =
    testGroup
        "parseMutantId"
        ( [ roundTrips "b7a283aa95a37618"
          , roundTrips "006f52e9102a8d3b"
          , roundTrips "0000000000000000"
          , roundTrips "ffffffffffffffff"
          ]
            <> [ testCase ("reads the golden id of " <> goldenDescription golden <> " as the id of its key") $ do
                    key <- buildKey golden
                    parseMutantId (goldenId golden) @?= Right (mutantIdOf key)
               | golden <- goldenKeys
               ]
            <> [ rejects "" EmptyDigest
               , rejects "b7a283aa95a3761" (WrongDigestLength 15)
               , rejects "b7a283aa95a376180" (WrongDigestLength 17)
               , rejects "@7a283aa95a37618" (NonHexadecimalCharacter 0 '@')
               , rejects "A7a283aa95a37618" (UppercaseDigit 0 'A')
               , rejects "B7a283aa95a37618" (UppercaseDigit 0 'B')
               , rejects "b7a283aa95a3761F" (UppercaseDigit 15 'F')
               , rejects "b7a283aa95a3761G" (NonHexadecimalCharacter 15 'G')
               , rejects "b7a283aa95a3761g" (NonHexadecimalCharacter 15 'g')
               , rejects "b7a283aa 5a37618" (NonHexadecimalCharacter 8 ' ')
               , rejects "b7a283aa95a3761é" (NonHexadecimalCharacter 15 'é')
               ]
        )
  where
    roundTrips :: Text -> TestTree
    roundTrips text =
        testCase ("reads " <> quoted text <> " and renders it unchanged") $
            (renderMutantId <$> parseMutantId text) @?= Right text

    rejects :: Text -> DigestRejection -> TestTree
    rejects text reason =
        testCase ("rejects " <> quoted text <> " as " <> show reason) $
            parseMutantId text @?= Left reason

keyFieldTests :: TestTree
keyFieldTests =
    testGroup
        "mutantKeyFields"
        [ testCase "lists the path, the four positions in decimal, the operator, the variant, the original, and the replacement" $ do
            key <- buildKey plusToMinus
            mutantKeyFields key @?= ["src/Layout.hs", "6", "28", "6", "29", "arithmetic-operator", "plus-to-minus", "+", "-"]
        , testCase "keeps an empty variant as an empty field" $ do
            key <- buildKey negatedCondition
            mutantKeyFields key @?= ["app/main.hs", "12", "7", "12", "12", "condition-negation", "", "n > 0", "not (n > 0)"]
        ]

netstringTests :: TestTree
netstringTests =
    testGroup
        "encodeNetstrings"
        ( [ testCase "encodes no fields as no bytes" $
                encodeNetstrings [] @?= ""
          , testCase "encodes abc as 3:abc," $
                encodeNetstrings ["abc"] @?= "3:abc,"
          , testCase "counts the UTF-8 bytes of a field, not its characters" $
                encodeNetstrings ["", "é"] @?= "0:,2:\xC3\xA9,"
          , testCase "keeps colons and commas inside a field" $
                encodeNetstrings [",", ":"] @?= "1:,,1::,"
          ]
            <> [ testCase ("encodes the fields of " <> goldenDescription golden <> " as the netstrings written by hand") $ do
                    key <- buildKey golden
                    encodeNetstrings (mutantKeyFields key) @?= encodeUtf8 (goldenNetstrings golden)
               | golden <- goldenKeys
               ]
        )

goldenIdTests :: TestTree
goldenIdTests =
    testGroup
        "mutantIdOf"
        [ testCase ("gives " <> goldenDescription golden <> " the id that md5 computed") $ do
            key <- buildKey golden
            renderMutantId (mutantIdOf key) @?= goldenId golden
        | golden <- goldenKeys
        ]

sourcePathTests :: TestTree
sourcePathTests =
    testGroup
        "parseSourcePath"
        [ accepts "src/Layout.hs"
        , accepts "Main.hs"
        , accepts "src/Layout/Ébauche.hs"
        , rejects "" EmptySourcePath
        , rejects "/work/layout/src/Layout.hs" AbsoluteSourcePath
        , rejects "src\\Layout.hs" BackslashInSourcePath
        ]
  where
    accepts :: Text -> TestTree
    accepts path =
        testCase ("accepts " <> quoted path <> " and renders it unchanged") $
            (renderSourcePath <$> parseSourcePath path) @?= Right path

    rejects :: Text -> SourcePathRejection -> TestTree
    rejects path reason =
        testCase ("rejects " <> quoted path <> " as " <> show reason) $
            parseSourcePath path @?= Left reason

sourceSpanTests :: TestTree
sourceSpanTests =
    testGroup
        "sourceSpan"
        [ accepts "a span within one line" (6, 28, 6, 29)
        , accepts "a span over three lines whose end column lies left of its start column" (1, 10, 3, 1)
        , accepts "an empty span" (4, 7, 4, 7)
        , rejects "a start line of 0" (0, 1, 1, 1) PositionBelowOne
        , rejects "a start column of 0" (1, 0, 1, 1) PositionBelowOne
        , rejects "an end column of 0" (1, 1, 2, 0) PositionBelowOne
        , rejects "an end line before the start line" (5, 3, 4, 9) EndBeforeStart
        , rejects "an end column before the start column on the same line" (5, 9, 5, 8) EndBeforeStart
        ]
  where
    accepts :: String -> (Int, Int, Int, Int) -> TestTree
    accepts description positions@(startLine, startColumn, endLine, endColumn) =
        testCase ("accepts " <> description <> " and keeps its positions") $
            ((\accepted -> (spanStartLine accepted, spanStartColumn accepted, spanEndLine accepted, spanEndColumn accepted)) <$> sourceSpan startLine startColumn endLine endColumn)
                @?= Right positions

    rejects :: String -> (Int, Int, Int, Int) -> SpanRejection -> TestTree
    rejects description (startLine, startColumn, endLine, endColumn) reason =
        testCase ("rejects " <> description <> " as " <> show reason) $
            sourceSpan startLine startColumn endLine endColumn @?= Left reason

operatorIdTests :: TestTree
operatorIdTests =
    testGroup
        "parseOperatorId"
        [ accepts "arithmetic-operator"
        , accepts "parity"
        , accepts "comparison-boundary"
        , rejects "" EmptyOperatorId
        , rejects "Arithmetic-operator" OperatorIdNotKebabCase
        , rejects "arithmetic_operator" OperatorIdNotKebabCase
        , rejects "arithmetic operator" OperatorIdNotKebabCase
        , rejects "-arithmetic" OperatorIdNotKebabCase
        , rejects "arithmetic-" OperatorIdNotKebabCase
        , rejects "arithmetic--operator" OperatorIdNotKebabCase
        , testCase "accepts the id of each operator of the catalog and renders it unchanged" $
            map (fmap renderOperatorId . parseOperatorId . familyName) [minBound .. maxBound] @?= map Right catalogIds
        ]
  where
    catalogIds :: [Text]
    catalogIds =
        [ "condition-negation"
        , "enumeration-constructor"
        , "arithmetic-operator"
        , "comparison-boundary"
        , "comparison-negation"
        , "boolean-connective"
        , "fold-monoid"
        , "list-slice"
        , "integral-division"
        , "boolean-constant"
        , "extremum"
        ]

    accepts :: Text -> TestTree
    accepts operator =
        testCase ("accepts " <> quoted operator <> " and renders it unchanged") $
            (renderOperatorId <$> parseOperatorId operator) @?= Right operator

    rejects :: Text -> OperatorIdRejection -> TestTree
    rejects operator reason =
        testCase ("rejects " <> quoted operator <> " as " <> show reason) $
            parseOperatorId operator @?= Left reason

quoted :: Text -> String
quoted text = "\"" <> Text.unpack text <> "\""
