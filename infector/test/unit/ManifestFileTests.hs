{-# LANGUAGE OverloadedStrings #-}

-- | The manifest reader: the manifests that it reads, the bytes that it refuses at each of its four steps, and its round trips through the encoder.
module ManifestFileTests (manifestFileTests) where

import ContractFiles (readContractFile)
import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import EncodingEdits (dropFinalLineFeed, firstDifference, replaceOnce, swapTwoElements)
import Infector.Core.ManifestFile (
    JsonType (ArrayType, IntegerType, ObjectType, StringType),
    ManifestDecodeFailure (InvalidMember, MalformedJson, NonCanonicalEncoding, UnsupportedSchema),
    MemberDefect (
        EmptyDeclarationPath,
        InvalidDigest,
        InvalidOperatorId,
        InvalidSourcePath,
        InvalidSpan,
        MissingMember,
        UnknownCode,
        WrongJsonType
    ),
    MemberStep (ArrayElement, MemberKey),
    decodeManifest,
 )
import Infector.Protocol.BooleanKernel qualified as Kernel
import Infector.Protocol.BooleanProof (
    ProofInput (LocatedProof, PeerProof, ProofInput),
    RuleScope (RuleScope),
    certifies,
    certifiesPair,
    encodeRuleScope,
    provesPair,
    provesRegion,
    readRuleScope,
 )
import Infector.Protocol.Digest (digestOf, parseDigest)
import Infector.Protocol.Manifest (
    IgnoreDirective (IgnoreDirective),
    Instrumentation (Instrumentation, instrumentationMutants),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented, InternalError),
    PluginIdentity (PluginIdentity, pluginBuild, pluginVersion),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    encodeManifest,
    moduleIgnoreDirectives,
    mutantRecordId,
    withIgnoreDirectives,
    withProofInputs,
 )
import Infector.Protocol.MutantIdentity (parseMutantId, parseOperatorId, parseSourcePath, sourceSpan)
import Infector.Protocol.Session (parseSessionDigest, sessionDigest)
import ManifestFileProperties (manifestFileProperties)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

manifestFileTests :: TestTree
manifestFileTests =
    testGroup
        "manifest file"
        [ localOption (mkTimeout 2000000) acceptedTests
        , malformedTests
        , schemaTests
        , memberTests
        , nonCanonicalTests
        , duplicateMemberTests
        , manifestFileProperties
        ]

{- | A member that occurs twice in one object, which the JSON parser reads as a single member.
The parser keeps one of the two values, so the reader may refuse the bytes at its third or at its fourth step.
-}
duplicateMemberTests :: TestTree
duplicateMemberTests =
    testGroup
        "duplicate members"
        [ refusesGoldenEditWithAnyFailure
            "refuses a unit that occurs twice, first as a string and then as a number"
            (replaceOnce "  \"unit\": \"layout-0.1.0.0-inplace\",\n" "  \"unit\": \"layout-0.1.0.0-inplace\",\n  \"unit\": 0,\n")
        , refusesGoldenEditWithAnyFailure
            "refuses a unit that occurs twice, first as a number and then as a string"
            (replaceOnce "  \"unit\": \"layout-0.1.0.0-inplace\",\n" "  \"unit\": 0,\n  \"unit\": \"layout-0.1.0.0-inplace\",\n")
        ]

-- | A test that the reader refuses an edit of the golden manifest, whatever the failure.
refusesGoldenEditWithAnyFailure :: String -> (ByteString -> IO ByteString) -> TestTree
refusesGoldenEditWithAnyFailure description edit =
    testCase description $ do
        variant <- edit =<< goldenBytes
        either (const (pure ())) (\manifest -> assertFailure ("read a manifest from refused bytes: " <> show manifest)) (decodeManifest variant)

acceptedTests :: TestTree
acceptedTests =
    testGroup
        "accepted"
        [ testCase "reads the shared golden manifest as a manifest that the encoder writes as the golden's bytes" $ do
            golden <- goldenBytes
            encodeManifest <$> decodeManifest golden @?= Right golden
        , testCase "preserves proof inputs in a format 2 manifest" $ do
            golden <- goldenBytes
            manifest <- either (fail . show) pure (decodeManifest golden)
            case manifestOutcome manifest of
                InternalError detail -> fail (show detail)
                Instrumented records -> do
                    record <- case instrumentationMutants records of
                        first : _ -> pure first
                        [] -> fail "The golden manifest requires a mutant"
                    let identifier = mutantRecordId (sourceFilePath (manifestSource manifest)) record
                        attached = manifest{manifestOutcome = withProofInputs records (Map.singleton identifier [ProofInput 1 "&00" "|00"])}
                        encoded = encodeManifest attached
                    assertBool "selects schema 2" (ByteString.isInfixOf "\"schema\": 2" encoded)
                    decodeManifest encoded @?= Right attached
                    let identified = manifest{manifestOutcome = withProofInputs records (Map.singleton identifier [LocatedProof [1] "&00" "|00"])}
                    assertBool "selects schema 3" (ByteString.isInfixOf "\"schema\": 3" (encodeManifest identified))
                    decodeManifest (encodeManifest identified) @?= Right identified
                    other <- valid (parseMutantId "4645e397e84d55e6")
                    let simple = LocatedProof [1] "&00" "|00"
                        path = LocatedProof [2] "%?tuv" "%?!fuv"
                        plain = ProofInput 1 "&00" "|00"
                        positions = manifest{manifestOutcome = withProofInputs records (Map.fromList [(identifier, [plain]), (other, [plain, simple])])}
                        mixed = manifest{manifestOutcome = withProofInputs records (Map.fromList [(identifier, [simple]), (other, [simple, path])])}
                    assertBool "selects schema 3 for one located proof among occurrence counts" (ByteString.isInfixOf "\"schema\": 3" (encodeManifest positions))
                    decodeManifest (encodeManifest positions) @?= Right positions
                    assertBool "selects schema 4 for one guarded path among simple proofs" (ByteString.isInfixOf "\"schema\": 4" (encodeManifest mixed))
                    decodeManifest (encodeManifest mixed) @?= Right mixed
                    let peer = PeerProof other [1] [1] "%u" "%u"
                        paired = manifest{manifestOutcome = withProofInputs records (Map.singleton identifier [peer])}
                    assertBool "selects schema 4 for a peer alone" (ByteString.isInfixOf "\"schema\": 4" (encodeManifest paired))
                    decodeManifest (encodeManifest paired) @?= Right paired
        , testCase "sorts ignore directives by source location and preserves stale directives with or without proof inputs" $ do
            golden <- goldenBytes
            manifest <- either (fail . show) pure (decodeManifest golden)
            case manifestOutcome manifest of
                InternalError detail -> fail (show detail)
                Instrumented result -> do
                    before <- either (fail . show) pure (sourceSpan 1 2 1 42)
                    after <- either (fail . show) pure (sourceSpan 9 1 9 33)
                    let keys = Set.fromList (map (mutantRecordId (sourceFilePath (manifestSource manifest))) (instrumentationMutants result))
                        matched = IgnoreDirective before "Unspecified order" keys
                        stale = IgnoreDirective after "No longer needed" Set.empty
                        proven = withProofInputs result (Map.fromSet (const [LocatedProof [1] "&00" "|00"]) keys)
                        check initial = do
                            let outcome = withIgnoreDirectives [stale, matched] initial
                                bytes = encodeManifest manifest{manifestOutcome = outcome}
                                expected = withIgnoreDirectives [matched, stale] initial
                            assertBool "selects schema 5" (ByteString.isInfixOf "\"schema\": 5" bytes)
                            decodeManifest bytes @?= Right manifest{manifestOutcome = expected}
                            encodeManifest manifest{manifestOutcome = withIgnoreDirectives [] outcome} @?= encodeManifest manifest{manifestOutcome = initial}
                            damaged <- replaceOnce "\"ignore-directives\":" "\"unexpected\":" bytes
                            decodeManifest damaged @?= Left (InvalidMember (MemberKey "ignore-directives" :| []) MissingMember)
                    assertBool "the matched directive needs an ID" (not (Set.null keys))
                    check (Instrumented result)
                    check proven
                    moduleIgnoreDirectives (withIgnoreDirectives [matched] (InternalError "failed")) @?= []
        , testCase "refuses repeated count-only proofs of one switch" $ do
            let same = ProofInput 1 "&00" "|00"
            certifies 2 [same, same] @?= False
        , testCase "distinguishes equal terms at separate switch positions" $ do
            let at positions = LocatedProof positions "&00" "|00"
            certifies 2 [at [2], at [1]] @?= True
            certifies 2 [at [1], at [1]] @?= False
            certifies 2 [at [1, 2], at [2]] @?= False
            certifies 2 [at [1, 3]] @?= False
            certifies 2 [at [1], at []] @?= False
            certifies 0 [] @?= False
        , testCase "rejects a rule scope from another build or session" $ do
            let build = digestOf "compiler plugin"
                session = sessionDigest "original session"
                bytes = encodeRuleScope build session (RuleScope False (Just ["package"]))
                observed plugin run = do
                    RuleScope disabled imports <- readRuleScope plugin run bytes
                    pure (disabled, imports)
            observed build session @?= Just (False, Just ["package"])
            observed (digestOf "different plugin") session @?= Nothing
            observed build (sessionDigest "different session") @?= Nothing
        , testCase "requires bounded complete evidence for all simultaneous edits" $ do
            certifies 1 [ProofInput 1 "&00" "|00"] @?= True
            certifies 1 [ProofInput 1 "&f&0f" "|f&0f"] @?= False
            certifies 2 [ProofInput 1 "&00" "|00"] @?= False
            certifies 2 [ProofInput 2 "&ff" "&tt"] @?= False
            certifies 2 [LocatedProof [1] "t" "t", LocatedProof [2] "t" "f"] @?= False
            certifies 1 [ProofInput 1 "8" "8"] @?= False
            certifies 1 [ProofInput 1 "0t" "0"] @?= False
            certifies 1 [ProofInput 1 "0" "|0t"] @?= False
            certifies 1 [ProofInput 1 "&0f" "f"] @?= False
            certifies 1 [ProofInput 1 "f" "&0f"] @?= False
        , testCase "requires a positive position in each region and two matching guarded paths for a pair" $ do
            peer <- valid (parseMutantId "b7a283aa95a37618")
            let pair = PeerProof peer [1] [1]
            provesRegion (LocatedProof [1, 0] "t" "t") @?= False
            provesPair (pair "%?tuu" "%?fuu") @?= False
            provesPair (pair "t" "t") @?= False
            provesPair (PeerProof peer [] [1] "%u" "%u") @?= False
            provesPair (PeerProof peer [1] [] "%u" "%u") @?= False
            provesPair (pair "%?tuv" "%?!fuv") @?= True
            let first = pair "%u" "%u"
                second = PeerProof peer [2] [2] "%?tuv"
            certifiesPair peer 2 2 [first, second "%?!fuv"] @?= True
            certifiesPair peer 2 2 [first, second "%?fuv"] @?= False
            certifies 1 [LocatedProof [1] "&00" "|00", first] @?= True
            certifies 1 [first] @?= False
        , testCase "distinguishes every slot and small signed constant in an affine term" $ do
            let slots = map Text.singleton ['0' .. '7']
                demand :: Text.Text -> Text.Text
                demand slot = "&" <> slot <> "f"
                agrees l r = certifies 1 [ProofInput 1 (demand l) (demand r)]
                terms = slots <> ["[" <> Text.pack (show n) <> "]" | n <- [-9 .. 9 :: Int]]
            [(l, r) | l <- slots, r <- slots, agrees l r] @?= [(slot, slot) | slot <- slots]
            [(l, r) | l <- terms, r <- terms, provesRegion (LocatedProof [1] ("~" <> l) ("~" <> r))] @?= [(t, t) | t <- terms]
            provesRegion (LocatedProof [1] "~[ 0]" "~[0]") @?= False
        , testCase "checks guarded paths with ordered demands and affine comparisons" $ do
            let agrees left right = certifies 1 [LocatedProof [1] left right]
            agrees "%?=01u?<01uu" "%?=01u?l01uu" @?= True
            agrees "%?=01u?<01uu" "%?!=01u?l01uu" @?= False
            agrees "%?>0[1114111]uu" "%?l0[1114111]uu" @?= False
            agrees "%?!>0[1114111]uu" "%?l0[1114111]uu" @?= True
            agrees "%?<+00++11[1]uu" "%?l+00++11[1]uu" @?= True
            agrees "%?<+00++11[2]uu" "%?l+00++11[2]uu" @?= False
            agrees "%?=01uu" "%?=10uu" @?= False
            agrees "%?&t=01uu" "%?=01uu" @?= True
            agrees "%?|t=01uu" "%?=01uu" @?= False
            agrees "%?!&=01>23uu" "%?|/01l23uu" @?= True
            agrees "%?!&=01>23uu" "%?|l23/01uu" @?= False
            agrees "%Cc01P<01uu" "%Cc01Pl01uu" @?= True
            agrees "%Cc01uP<01u" "%Cc01uPl01u" @?= False
            agrees "%?=01uv" "%?=01uu" @?= False
            agrees "%?>01u?<01uv" "%?>01uCc01uvu" @?= True
            agrees "%?>01u?<01uv" "%?>01uCc01uuv" @?= False
            agrees "~++01[0]" "~+-0[0]1" @?= True
            agrees "~+0-11" "~-0-11" @?= True
            agrees "~+01" "~+10" @?= False
            agrees "~[1]" "~[2]" @?= False
            agrees "~[-1]" "~[-2]" @?= False
            agrees "~0" "~+00" @?= False
            agrees "~+08" "~+08" @?= False
            let nested = "%?" <> Text.replicate 64 "!" <> "tuu"
            agrees nested nested @?= False
        , testCase "accepts Boolean terms and guarded paths up to and including 64 tokens" $ do
            let accepted term = certifies 1 [LocatedProof [1] term term]
                negated n = Text.replicate n "!" <> "t"
            accepted (negated 63) @?= True
            accepted (negated 64) @?= False
            accepted ("%?" <> negated 60 <> "uu") @?= True
            accepted ("%?" <> negated 61 <> "uu") @?= False
        , localOption (mkTimeout 5000000) . testCase "restricts comparison outcomes along reachable paths behind fourteen short-circuit tests" $ do
            let prefix = "%?" <> foldMap (\n -> "|=0[" <> Text.pack (show n) <> "]") [1 .. 14 :: Int]
                path predicate = prefix <> predicate <> "uu"
                agrees left right = certifies 1 [LocatedProof [1] (path left) (path right)]
            agrees "!>0[15]" "l0[15]" @?= True
            agrees "<0[1]" "l0[1]" @?= True
            agrees "<0[15]" "l0[15]" @?= False
        , testCase "preserves the order of eight mandatory Boolean demands" $ do
            let inputs = map Text.singleton ['0' .. '7']
                term :: (Text.Text -> Text.Text) -> [Text.Text] -> Text.Text
                term force order = foldMap (\i -> "&" <> force i) order <> "t"
                left = term (\i -> "?" <> i <> "tt") inputs
                right = term (\i -> "|&" <> i <> "ft")
                agrees order = certifies 1 [LocatedProof [1] left (right order)]
            agrees inputs @?= True
            agrees (reverse inputs) @?= False
        , testCase "checks the sixty-four node bound on both sides before comparing decisions" $ do
            let yes = Kernel.Literal True
                no = Kernel.Literal False
                padded count = foldr ($) yes (replicate count Kernel.Negate)
                test = padded 62
                rejects term = do
                    Kernel.equivalent term yes @?= False
                    Kernel.equivalent yes term @?= False
                small = Kernel.Opaque 1
                choice condition = Kernel.Decide condition small (Kernel.Opaque 2)
            Kernel.equivalent (padded 63) no @?= True
            Kernel.equivalent test yes @?= True
            rejects (Kernel.Conjoin test yes)
            rejects (Kernel.Disjoin test no)
            rejects (Kernel.Branch test yes no)
            Kernel.equivalent_branches (choice (padded 60)) small @?= True
            Kernel.equivalent_branches (choice test) small @?= False
            Kernel.equivalent_branches small (choice test) @?= False
        , testCase "checks opaque branches and bounded affine terms at the protocol boundary" $ do
            let agrees x y = certifies 1 [LocatedProof [1] x y]
            certifies 1 [ProofInput 1 "@?0u?0uu" "@?0u?0vu"] @?= False
            certifies 1 [ProofInput 1 "#+x[0]" "#-x[0]"] @?= False
            agrees "@?fuu" "@u" @?= False
            agrees "@?fuv" "@v" @?= False
            agrees "@?0u?0uu" "@?0u?0vu" @?= True
            agrees "@?0u?0uu" "@?0v?0uu" @?= False
            agrees "#+x[0]" "#-x[0]" @?= True
            agrees "#<+xx[1]" "#l+xx[1]" @?= True
            agrees "#<x[0]" "#lx[0]" @?= False
            agrees "#-xx" "#[0]" @?= False
            agrees "#[1e8]" "#[1e8]" @?= False
        , testCase "keeps opaque leaves distinct from a false guard in either branch" $ do
            let agrees x y = certifies 1 [LocatedProof [1] x y]
            agrees "%?tvPf" "%?fvPf" @?= False
            agrees "%?tPfv" "%?fPfv" @?= False
            agrees "%?tvPf" "%?tvPt" @?= True
            agrees "%?fPfv" "%?fPtv" @?= True
        , testCase "requires equal slopes and offsets for integer proofs" $ do
            let agrees x y = certifies 1 [LocatedProof [1] x y]
            agrees "#+x[1]" "#+[1]x" @?= True
            agrees "#+x[1]" "#++xx[1]" @?= False
            agrees "#+x[1]" "#+x[2]" @?= False
            agrees "#<+x[1][0]" "#<++xx[1][0]" @?= False
            agrees "#<+x[1][0]" "#<+x[2][0]" @?= False
        , testCase "counts every decimal digit before reading an integer proof" $ do
            let agrees x y = certifies 1 [LocatedProof [1] x y]
                padded sign zeros = "#[" <> sign <> Text.replicate zeros "0" <> "1]"
            agrees (padded "" 77) "#[1]" @?= True
            agrees (padded "-" 77) "#[-1]" @?= True
            agrees (padded "" 78) "#[1]" @?= False
            agrees (padded "-" 78) "#[-1]" @?= False
            agrees "#[ 1]" "#[1]" @?= False
            agrees "#[0x1]" "#[1]" @?= False
        , testCase "enforces integer size, node and demand boundaries" $ do
            let agrees x y = certifies 1 [LocatedProof [1] x y]
                literal :: Integer -> Text.Text
                literal n = "#[" <> Text.pack (show n) <> "]"
                limit = 2 ^ (256 :: Int) :: Integer
                sumOf n = "#" <> Text.replicate n "+" <> "x" <> Text.replicate n "[0]"
            mapM_ (\n -> agrees (literal n) (literal n) @?= True) [limit - 1, 1 - limit]
            mapM_ (\n -> agrees (literal n) (literal n) @?= False) [limit, negate limit]
            agrees (sumOf 31) "#x" @?= True
            agrees (sumOf 32) "#x" @?= False
            agrees "#g[-3]+xx" "#>[-3]+xx" @?= True
            agrees "#g[-4]+xx" "#>[-4]+xx" @?= False
            agrees "#-xx" "#-xx" @?= True
            agrees "@?0uu" "@?!0uu" @?= False
            agrees "@?0uu" "@?1uu" @?= False
            agrees "#+[0]x" "x" @?= False
        , testCase "reads the encoding of an internal error as that manifest with its detail" $ do
            manifest <- internalErrorManifest
            decodeManifest (encodeManifest manifest) @?= Right manifest
        ]

-- | The first step: bytes that aren't one JSON value in UTF-8.
malformedTests :: TestTree
malformedTests =
    testGroup
        "malformed JSON"
        [ refusesAsMalformed "refuses the golden manifest cut in half as malformed JSON" $ \golden ->
            pure (ByteString.take (ByteString.length golden `div` 2) golden)
        , refusesAsMalformed "refuses the golden manifest with a word in Latin-1 inside a string as malformed JSON" $
            replaceOnce "Gr\xC3\xB6\xC3\x9F" "Gr\xF6\xDF"
        , refusesAsMalformed "refuses the golden manifest after a UTF-8 byte order mark as malformed JSON, since the JSON parser doesn't skip the mark" $ \golden ->
            pure ("\xEF\xBB\xBF" <> golden)
        ]

-- | A test that the reader refuses an edit of the golden manifest as malformed JSON, whatever the parser's message.
refusesAsMalformed :: String -> (ByteString -> IO ByteString) -> TestTree
refusesAsMalformed description edit =
    testCase description $ do
        variant <- edit =<< goldenBytes
        case decodeManifest variant of
            Left (MalformedJson _) -> pure ()
            result -> assertFailure ("expected MalformedJson with any message, but got " <> show result)

-- | Reject a missing or unsupported manifest schema before reading the remaining members.
schemaTests :: TestTree
schemaTests =
    testGroup
        "schema"
        [ refusesGoldenEdit
            "requires ignore directives in schema 5"
            (replaceOnce "\"schema\": 1," "\"schema\": 5,")
            (InvalidMember (MemberKey "ignore-directives" :| []) MissingMember)
        , refusesGoldenEdit
            "refuses schema 6 as an unsupported schema with the number 6"
            (replaceOnce "\"schema\": 1," "\"schema\": 6,")
            (UnsupportedSchema (Just 6))
        , refusesGoldenEdit
            "refuses a manifest without the member schema as an unsupported schema without a number"
            (replaceOnce "  \"schema\": 1,\n" "")
            (UnsupportedSchema Nothing)
        , refusesGoldenEdit
            "refuses a schema that is the string \"1\" as an unsupported schema without a number"
            (replaceOnce "\"schema\": 1," "\"schema\": \"1\",")
            (UnsupportedSchema Nothing)
        , refusesGoldenEdit
            "refuses an array around the golden manifest as an unsupported schema without a number"
            (\golden -> pure ("[" <> golden <> "]"))
            (UnsupportedSchema Nothing)
        , refusesGoldenEdit
            "refuses schema 6 before reading an unknown status"
            (replaceOnce "\"schema\": 1," "\"schema\": 6," >=> replaceOnce "\"status\": \"instrumented\"" "\"status\": \"skipped\"")
            (UnsupportedSchema (Just 6))
        ]

{- | The third step: a missing member, a member of another JSON type, or a member whose value the protocol refuses.
Each variant has one member at fault, and the expected defect of a refused value is the protocol's own rejection of it.
-}
memberTests :: TestTree
memberTests =
    testGroup
        "members"
        [ refusesGoldenEdit
            "refuses a mutant without occurrences as a missing member with its path"
            (replaceOnce "      ],\n      \"occurrences\": 1\n" "      ]\n")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 0, MemberKey "occurrences"]) MissingMember)
        , refusesGoldenEdit
            "refuses occurrences that are a string as a member that must be an integer"
            (replaceOnce "\"occurrences\": 2" "\"occurrences\": \"2\"")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 1, MemberKey "occurrences"]) (WrongJsonType IntegerType))
        , testCase "refuses a plugin build in uppercase hexadecimal digits as an invalid digest" $ do
            rejection <- refusal (parseDigest "19D7EC1EB571F50A")
            assertGoldenEditRefused
                (replaceOnce "\"build\": \"19d7ec1eb571f50a\"" "\"build\": \"19D7EC1EB571F50A\"")
                (InvalidMember (MemberKey "plugin" :| [MemberKey "build"]) (InvalidDigest rejection))
        , testCase "refuses a skipped region whose end comes before its start as an invalid span" $ do
            rejection <- refusal (sourceSpan 20 1 19 3)
            assertGoldenEditRefused
                (replaceOnce "\"end-line\": 22," "\"end-line\": 19,")
                (InvalidMember (MemberKey "skipped-regions" :| [ArrayElement 0, MemberKey "span"]) (InvalidSpan rejection))
        , refusesGoldenEdit
            "refuses an unknown reason code of a rejected candidate"
            (replaceOnce "\"reason\": \"core-lint\"" "\"reason\": \"core-lint-failure\"")
            (InvalidMember (MemberKey "rejected" :| [ArrayElement 0, MemberKey "reason"]) (UnknownCode "core-lint-failure"))
        , refusesGoldenEdit
            "refuses an unknown status"
            (replaceOnce "\"status\": \"instrumented\"" "\"status\": \"skipped\"")
            (InvalidMember (MemberKey "status" :| []) (UnknownCode "skipped"))
        , refusesGoldenEdit
            "refuses an unknown reason of a skipped region"
            (replaceOnce "\"reason\": \"splice\"" "\"reason\": \"quasi-quote\"")
            (InvalidMember (MemberKey "skipped-regions" :| [ArrayElement 0, MemberKey "reason"]) (UnknownCode "quasi-quote"))
        , testCase "refuses an absolute source path as an invalid source path" $ do
            rejection <- refusal (parseSourcePath "/src/Layout.hs")
            assertGoldenEditRefused
                (replaceOnce "\"path\": \"src/Layout.hs\"" "\"path\": \"/src/Layout.hs\"")
                (InvalidMember (MemberKey "source" :| [MemberKey "path"]) (InvalidSourcePath rejection))
        , testCase "refuses an operator id in mixed case as an invalid operator id" $ do
            rejection <- refusal (parseOperatorId "String-Literal")
            assertGoldenEditRefused
                (replaceOnce "\"operator\": \"string-literal\"" "\"operator\": \"String-Literal\"")
                (InvalidMember (MemberKey "mutants" :| [ArrayElement 1, MemberKey "operator"]) (InvalidOperatorId rejection))
        , refusesGoldenEdit
            "refuses an empty declaration path"
            (replaceOnce "\"declaration-path\": [\n        \"rowWidth\"\n      ]," "\"declaration-path\": [],")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 0, MemberKey "declaration-path"]) EmptyDeclarationPath)
        , refusesGoldenEdit
            "refuses a source that is a string as a member that must be an object"
            (replaceOnce "\"source\": {\n    \"path\": \"src/Layout.hs\",\n    \"hash\": \"9a033cd03a7ef49c\"\n  }," "\"source\": \"src/Layout.hs\",")
            (InvalidMember (MemberKey "source" :| []) (WrongJsonType ObjectType))
        , refusesGoldenEdit
            "refuses a declaration path that is a string as a member that must be an array"
            (replaceOnce "\"declaration-path\": [\n        \"caption\",\n        \"label\"\n      ]," "\"declaration-path\": \"caption\",")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 1, MemberKey "declaration-path"]) (WrongJsonType ArrayType))
        , refusesGoldenEdit
            "refuses a unit that is a number as a member that must be a string"
            (replaceOnce "\"unit\": \"layout-0.1.0.0-inplace\"" "\"unit\": 0")
            (InvalidMember (MemberKey "unit" :| []) (WrongJsonType StringType))
        , testCase "refuses a mutant id in uppercase as an invalid digest at that id, before the comparison with the derived id" $ do
            rejection <- refusal (parseMutantId "B7A283AA95A37618")
            assertGoldenEditRefused
                (replaceOnce "\"id\": \"b7a283aa95a37618\"" "\"id\": \"B7A283AA95A37618\"")
                (InvalidMember (MemberKey "mutants" :| [ArrayElement 0, MemberKey "id"]) (InvalidDigest rejection))
        , testCase "refuses a session digest of 15 digits as an invalid digest" $ do
            rejection <- refusal (parseSessionDigest "800ecb77ff2d1b1")
            assertGoldenEditRefused
                (replaceOnce "\"session\": \"800ecb77ff2d1b1b\"" "\"session\": \"800ecb77ff2d1b1\"")
                (InvalidMember (MemberKey "session" :| []) (InvalidDigest rejection))
        , testCase "refuses a source hash with a letter beyond f as an invalid digest" $ do
            rejection <- refusal (parseDigest "9a033cd03a7ef49z")
            assertGoldenEditRefused
                (replaceOnce "\"hash\": \"9a033cd03a7ef49c\"" "\"hash\": \"9a033cd03a7ef49z\"")
                (InvalidMember (MemberKey "source" :| [MemberKey "hash"]) (InvalidDigest rejection))
        , refusesGoldenEdit
            "refuses a replacement of a rejected candidate that holds null as a member that must be a string"
            (replaceOnce "\"replacement\": \"<=\"" "\"replacement\": null")
            (InvalidMember (MemberKey "rejected" :| [ArrayElement 0, MemberKey "replacement"]) (WrongJsonType StringType))
        , refusesGoldenEdit
            "refuses occurrences with a fraction as a member that must be an integer"
            (replaceOnce "\"occurrences\": 2" "\"occurrences\": 2.5")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 1, MemberKey "occurrences"]) (WrongJsonType IntegerType))
        , refusesGoldenEdit
            "refuses occurrences with an exponent beyond the range of Int as a member that must be an integer"
            (replaceOnce "\"occurrences\": 2" "\"occurrences\": 2e1000000000")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 1, MemberKey "occurrences"]) (WrongJsonType IntegerType))
        , refusesGoldenEdit
            "refuses a span without its end column as a missing member inside the span"
            (replaceOnce "\"end-line\": 6,\n        \"end-column\": 29\n" "\"end-line\": 6\n")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 0, MemberKey "span", MemberKey "end-column"]) MissingMember)
        , testCase "refuses a span that starts at column 0 as an invalid span" $ do
            rejection <- refusal (sourceSpan 20 0 22 3)
            assertGoldenEditRefused
                (replaceOnce "\"start-column\": 1," "\"start-column\": 0,")
                (InvalidMember (MemberKey "skipped-regions" :| [ArrayElement 0, MemberKey "span"]) (InvalidSpan rejection))
        , refusesGoldenEdit
            "refuses a number in a declaration path as an element that must be a string"
            (replaceOnce "        \"caption\",\n" "        7,\n")
            (InvalidMember (MemberKey "mutants" :| [ArrayElement 1, MemberKey "declaration-path", ArrayElement 0]) (WrongJsonType StringType))
        , testCase "refuses a string among the mutants as an element that must be an object" $
            assertEditRefused
                withoutCandidates
                (replaceOnce "\"mutants\": []," "\"mutants\": [\n    \"not a mutant\"\n  ],")
                (InvalidMember (MemberKey "mutants" :| [ArrayElement 0]) (WrongJsonType ObjectType))
        , testCase "refuses an instrumented module without skipped regions as a missing member" $
            assertEditRefused
                withoutCandidates
                (replaceOnce "  \"rejected\": [],\n  \"skipped-regions\": []\n" "  \"rejected\": []\n")
                (InvalidMember (MemberKey "skipped-regions" :| []) MissingMember)
        , testCase "refuses rejected candidates in an object as a member that must be an array" $
            assertEditRefused
                withoutCandidates
                (replaceOnce "\"rejected\": []," "\"rejected\": {},")
                (InvalidMember (MemberKey "rejected" :| []) (WrongJsonType ArrayType))
        , testCase "refuses an internal error without its detail as a missing member" $
            assertEditRefused
                (encodeManifest . (\manifest -> manifest{manifestOutcome = InternalError "boom"}) <$> internalErrorManifest)
                (replaceOnce "  \"status\": \"internal-error\",\n  \"detail\": \"boom\"\n" "  \"status\": \"internal-error\"\n")
                (InvalidMember (MemberKey "detail" :| []) MissingMember)
        , testCase "refuses an invalid digest in reordered members as an invalid digest, because the members come before the encoding" $ do
            rejection <- refusal (parseDigest "19D7EC1EB571F50A")
            assertGoldenEditRefused
                ( replaceOnce
                    "    \"version\": \"0\",\n    \"build\": \"19d7ec1eb571f50a\"\n"
                    "    \"build\": \"19D7EC1EB571F50A\",\n    \"version\": \"0\"\n"
                )
                (InvalidMember (MemberKey "plugin" :| [MemberKey "build"]) (InvalidDigest rejection))
        ]

{- | The fourth step: bytes that read as a manifest, for which the encoder writes other bytes.
Each variant edits bytes that the encoder wrote, so the encoder writes those bytes again for the manifest that the variant reads as.
-}
nonCanonicalTests :: TestTree
nonCanonicalTests =
    testGroup
        "non-canonical encoding"
        [ refusesAsNonCanonical
            "refuses the two members of the plugin in reverse order"
            goldenBytes
            ( replaceOnce
                "    \"version\": \"0\",\n    \"build\": \"19d7ec1eb571f50a\"\n"
                "    \"build\": \"19d7ec1eb571f50a\",\n    \"version\": \"0\"\n"
            )
        , refusesAsNonCanonical
            "refuses a member that the encoder doesn't write"
            goldenBytes
            (replaceOnce "  \"status\": \"instrumented\",\n" "  \"comment\": \"\",\n  \"status\": \"instrumented\",\n")
        , refusesAsNonCanonical
            "refuses a mutant id that differs from the id derived from the mutant's key"
            goldenBytes
            (replaceOnce "\"id\": \"b7a283aa95a37618\"" "\"id\": \"b7a283aa95a37619\"")
        , refusesAsNonCanonical
            "refuses the two mutants in reverse order"
            goldenBytes
            (swapTwoElements "mutants")
        , refusesAsNonCanonical
            "refuses a line feed after the final line feed"
            goldenBytes
            (\golden -> pure (golden <> "\n"))
        , refusesAsNonCanonical
            "refuses the bytes without their final line feed"
            goldenBytes
            dropFinalLineFeed
        , refusesAsNonCanonical
            "refuses a space before the golden manifest, which JSON allows"
            goldenBytes
            (\golden -> pure (" " <> golden))
        , refusesAsNonCanonical
            "refuses schema written as 1.0, which passes the step of the schema"
            goldenBytes
            (replaceOnce "\"schema\": 1," "\"schema\": 1.0,")
        , refusesAsNonCanonical
            "refuses occurrences written as 2.0"
            goldenBytes
            (replaceOnce "\"occurrences\": 2" "\"occurrences\": 2.0")
        , refusesAsNonCanonical
            "refuses the collections of an instrumented module beside an internal error and its detail"
            (encodeManifest <$> internalErrorManifest)
            (replaceOnce "  \"status\": \"internal-error\",\n" "  \"status\": \"internal-error\",\n  \"mutants\": [],\n  \"rejected\": [],\n  \"skipped-regions\": [],\n")
        ]

-- | A test that the reader refuses an edit of the encoder's bytes as a non-canonical encoding at the first byte where the edit differs from those bytes.
refusesAsNonCanonical :: String -> IO ByteString -> (ByteString -> IO ByteString) -> TestTree
refusesAsNonCanonical description encoded edit =
    testCase description $ do
        canonical <- encoded
        variant <- edit canonical
        assertBool "the edit leaves the encoder's bytes unchanged" (variant /= canonical)
        decodeManifest variant @?= Left (NonCanonicalEncoding (firstDifference variant canonical))

-- | A test that the reader refuses an edit of the golden manifest with exactly this failure.
refusesGoldenEdit :: String -> (ByteString -> IO ByteString) -> ManifestDecodeFailure -> TestTree
refusesGoldenEdit description edit failure = testCase description (assertGoldenEditRefused edit failure)

assertGoldenEditRefused :: (ByteString -> IO ByteString) -> ManifestDecodeFailure -> Assertion
assertGoldenEditRefused = assertEditRefused goldenBytes

-- | Asserts that the reader refuses an edit of these bytes with exactly this failure.
assertEditRefused :: IO ByteString -> (ByteString -> IO ByteString) -> ManifestDecodeFailure -> Assertion
assertEditRefused original edit failure = do
    variant <- edit =<< original
    decodeManifest variant @?= Left failure

-- | The rejection of a value that the protocol refuses, or a failed assertion when the protocol accepts the value.
refusal :: (Show a) => Either rejection a -> IO rejection
refusal = either pure (\value -> assertFailure ("the protocol accepts a value that the test expects it to refuse: " <> show value))

-- | The bytes of the golden manifest that the plugin's encoder tests write.
goldenBytes :: IO ByteString
goldenBytes = readContractFile "manifest.json"

-- | The manifest of a module after an internal error, whose detail holds characters that the encoder escapes and characters beyond ASCII.
internalErrorManifest :: IO Manifest
internalErrorManifest = do
    path <- valid (parseSourcePath "src/Layout/Broken.hs")
    pure
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = "0", pluginBuild = digestOf "plugin sources"}
            , manifestSession = sessionDigest "session bytes"
            , manifestUnit = "layout-0.1.0.0-inplace"
            , manifestModule = "Layout.Broken"
            , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = digestOf "module Layout.Broken where\n"}
            , manifestOutcome = InternalError "source changed: \"src/Layout/Broken.hs\" \\ Größe\n\tat \ESC[1m‘Layout.Broken’\ESC[0m\NUL"
            }

-- | The encoding of an instrumented module whose three collections are empty.
withoutCandidates :: IO ByteString
withoutCandidates = encodeManifest . (\manifest -> manifest{manifestOutcome = Instrumented (Instrumentation [] [] [])}) <$> internalErrorManifest

valid :: (Show rejection) => Either rejection a -> IO a
valid = either (\rejection -> assertFailure ("a manifest fixture holds a rejected field: " <> show rejection)) pure
