{-# LANGUAGE OverloadedStrings #-}

-- | The manifest that the plugin writes for a mutable module, and only for one, and the mutants that it lists whatever the unit.
module ManifestTests (manifestTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.List (sort)
import Harness.Session (CompileRequest (requestPlugin), Harness, Optimisation (O0, O1), PluginUse (WithoutPlugin), compile, compileWithCoverage)
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot, workspaceUnitId), withWorkspace)
import Outcomes (assertCompiled)
import PluginSessions (
    assertOnlyManifest,
    expectedManifest,
    filesBelow,
    interfaceOf,
    manifestSuffix,
    plumbing,
    sessionPath,
    withPlugin,
    writeSession,
    writeSessionFile,
 )
import SwitchBuilds (buildInstrumented)
import SwitchPrograms (activation, activationSites)
import System.Directory (doesFileExist)
import System.FilePath (makeRelative, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

manifestTests :: Harness -> TestTree
manifestTests harness =
    testGroup
        "manifest"
        ([mutableModuleTest harness optimisation | optimisation <- [minBound .. maxBound]] <> [atomicWriteTest harness, unitIndependenceTest harness, excludedEvidenceTest harness, writtenIdentityTest harness, bignumImportEvidenceTest harness, integerComparisonEvidenceTest harness] <> concat [[booleanEvidenceTest harness optimisation, nestedEvidenceTest harness optimisation, nonstandardEvidenceTest harness optimisation] | optimisation <- [minBound .. maxBound]])

nonstandardEvidenceTest :: Harness -> Optimisation -> TestTree
nonstandardEvidenceTest harness optimisation =
    testCase ("measures nonstandard arithmetic and guarded matches at " <> show optimisation) $
        mapM_
            check
            [ Char8.unlines
                [ "{-# LANGUAGE FlexibleContexts #-}"
                , "module Limits where"
                , "given :: Num Integer => Integer -> Integer"
                , "given x = x + 0"
                , "givenOrd :: Ord Integer => Integer -> Bool"
                , "givenOrd x = x + x < 1"
                , "polymorphic :: Num a => a -> a"
                , "polymorphic x = x + 0"
                , "machine :: Int -> Int"
                , "machine x = x + 0"
                , "floating :: Double -> Double"
                , "floating x = x + 0"
                , "two :: Integer -> Integer -> Integer"
                , "two x y = x + (y - 1)"
                , "guarded :: Bool -> Bool -> Int -> Int"
                , "guarded p q x = case p of { True | q -> x; _ -> if p then x + 1 else x }"
                ]
            , Char8.unlines
                [ "{-# LANGUAGE RebindableSyntax #-}"
                , "module Limits where"
                , "import Prelude hiding (fromInteger)"
                , "fromInteger :: Integer -> Integer"
                , "fromInteger = succ"
                , "increment :: Integer -> Integer"
                , "increment x = x + 0"
                ]
            ]
  where
    check source = withWorkspace $ \workspace -> do
        let path = workspaceRoot workspace </> "Limits.hs"
        Char8.writeFile path source
        session <- writeSessionFile workspace (workspaceRoot workspace) [path]
        result <- compile harness (withPlugin workspace optimisation [sessionPath session] [path])
        assertCompiled result
        interface <- interfaceOf result "Limits"
        bytes <- Char8.readFile (interface <> manifestSuffix)
        assertBool "installs arithmetic switches" (Char8.isInfixOf "plus-to-minus" bytes)
        assertBool "exports no proof for excluded semantics" (not (Char8.isInfixOf "\"proofs\"" bytes))

nestedEvidenceTest :: Harness -> Optimisation -> TestTree
nestedEvidenceTest harness optimisation =
    testCase ("certifies a reachable affine edit inside an opaque branch at " <> show optimisation) . withWorkspace $ \workspace -> do
        let path = workspaceRoot workspace </> "Nested.hs"
        Char8.writeFile path "module Nested where\nnested :: Bool -> Integer -> Integer\nnested p x = if p then x + 0 else x + 1\n"
        session <- writeSessionFile workspace (workspaceRoot workspace) [path]
        result <- compile harness (withPlugin workspace optimisation [sessionPath session] [path])
        assertCompiled result
        interface <- interfaceOf result "Nested"
        bytes <- Char8.readFile (interface <> manifestSuffix)
        assertBool "the reachable identity has an independent proof" (Char8.isInfixOf "\"replacement\": \"#-x[0]\"" bytes)
        assertBool "the reachable edit by one requires measurement" (not (Char8.isInfixOf "\"replacement\": \"#-x[1]\"" bytes))

booleanEvidenceTest :: Harness -> Optimisation -> TestTree
booleanEvidenceTest harness optimisation =
    testCase ("records simultaneous Boolean demand evidence at " <> show optimisation) . withWorkspace $ \workspace -> do
        let path = workspaceRoot workspace </> "Logic.hs"
        Char8.writeFile path "module Logic where\nsame, strict :: Bool -> Bool\nsame p = p && p\nstrict p = False && (p && False)\n"
        session <- writeSessionFile workspace (workspaceRoot workspace) [path]
        result <- compile harness (withPlugin workspace optimisation [sessionPath session] [path])
        assertCompiled result
        interface <- interfaceOf result "Logic"
        bytes <- Char8.readFile (interface <> manifestSuffix)
        assertBool "records each switch position" (Char8.isInfixOf "\"positions\"" bytes)
        assertBool "retains the two occurrences of the same bound variable" (Char8.isInfixOf "\"original\": \"&00\"" bytes && Char8.isInfixOf "\"replacement\": \"|00\"" bytes)
        assertBool "refuses a short-circuit change that can force bottom" (not (Char8.isInfixOf "\"replacement\": \"|f&0f\"" bytes))

writtenIdentityTest :: Harness -> TestTree
writtenIdentityTest harness = testCase "keeps source calls to id outside the Boolean proof fragment" . withWorkspace $ \workspace -> do
    let path = workspaceRoot workspace </> "Logic.hs"
    Char8.writeFile path "module Logic where\nsame :: Bool -> Bool\nsame p = id p && p\n"
    session <- writeSessionFile workspace (workspaceRoot workspace) [path]
    result <- compile harness (withPlugin workspace O1 [sessionPath session] [path])
    assertCompiled result
    interface <- interfaceOf result "Logic"
    bytes <- Char8.readFile (interface <> manifestSuffix)
    assertBool "installs the connective mutation" (Char8.isInfixOf "and-to-or" bytes)
    assertBool "requires measurement for the written call" (not (Char8.isInfixOf "\"replacement\": \"|00\"" bytes))

{- | A module that imports the module of integer operations through @base@ keeps its Boolean proofs with rewrite rules on.
GHC 9.12 defines that module in @ghc-bignum@, and GHC 9.14 defines it in @base@.
-}
bignumImportEvidenceTest :: Harness -> TestTree
bignumImportEvidenceTest harness = testCase "keeps Boolean proofs over an import of GHC.Num.Integer" . withWorkspace $ \workspace -> do
    let path = workspaceRoot workspace </> "Logic.hs"
    Char8.writeFile path "module Logic where\nimport GHC.Num.Integer (integerAdd)\nsame :: Bool -> Bool\nsame p = p && p\nsucceeding :: Integer -> Integer\nsucceeding = integerAdd 1\n"
    session <- writeSessionFile workspace (workspaceRoot workspace) [path]
    result <- compile harness (withPlugin workspace O1 [sessionPath session] [path])
    assertCompiled result
    interface <- interfaceOf result "Logic"
    bytes <- Char8.readFile (interface <> manifestSuffix)
    assertBool "retains the proof of the connective mutation" (Char8.isInfixOf "\"replacement\": \"|00\"" bytes)

{- | A comparison of two @Integer@ values gets the proof of its boundary mutation.
GHC 9.12 defines the @Eq@ and @Ord@ instances of @Integer@ in @ghc-bignum@, and GHC 9.14 defines them in @ghc-internal@.
-}
integerComparisonEvidenceTest :: Harness -> TestTree
integerComparisonEvidenceTest harness = testCase "certifies the boundary of an Integer comparison" . withWorkspace $ \workspace -> do
    let path = workspaceRoot workspace </> "Limits.hs"
    Char8.writeFile path "module Limits where\nboundary :: Integer -> Bool\nboundary x = x + x < 1\n"
    session <- writeSessionFile workspace (workspaceRoot workspace) [path]
    result <- compile harness (withPlugin workspace O1 [sessionPath session] [path])
    assertCompiled result
    interface <- interfaceOf result "Limits"
    bytes <- Char8.readFile (interface <> manifestSuffix)
    assertBool "proves that an odd bound admits no Integer between the two comparisons" (Char8.isInfixOf "\"replacement\": \"#l+xx[1]\"" bytes)

excludedEvidenceTest :: Harness -> TestTree
excludedEvidenceTest harness =
    testCase "omits Boolean proofs under coverage and user rewrite rules" $
        mapM_ check [(True, ""), (False, "{-# RULES \"observed\" forall p. same p = False #-}\n")]
  where
    check (coverage, rules) = withWorkspace $ \workspace -> do
        let path = workspaceRoot workspace </> "Logic.hs"
        Char8.writeFile path ("module Logic where\nsame :: Bool -> Bool\n{-# NOINLINE same #-}\nsame p = p && p\n" <> rules)
        session <- writeSessionFile workspace (workspaceRoot workspace) [path]
        let build = if coverage then compileWithCoverage harness (workspaceOutput workspace) else compile harness
        result <- build (withPlugin workspace O1 [sessionPath session] [path])
        assertCompiled result
        interface <- interfaceOf result "Logic"
        bytes <- Char8.readFile (interface <> manifestSuffix)
        assertBool "the accepted edit remains measurable" (Char8.isInfixOf "and-to-or" bytes)
        assertBool "an observed module carries no proof" (not (Char8.isInfixOf "\"proofs\"" bytes))

{- | Two modules compile, and only the one in the session's mutable set gets a manifest.
The other module's interface file proves that the session compiled it.
-}
mutableModuleTest :: Harness -> Optimisation -> TestTree
mutableModuleTest harness optimisation =
    testCase ("writes one manifest, beside the interface of the mutable module, and none for the other module at " <> show optimisation) . withWorkspace $ \workspace -> do
        session <- writeSession workspace ["Mutable.hs"]
        result <- compile harness (withPlugin workspace optimisation [sessionPath session] [plumbing "Mutable.hs", plumbing "Consumer.hs"])
        assertCompiled result
        consumerInterface <- interfaceOf result "Consumer"
        hasConsumerInterface <- doesFileExist consumerInterface
        assertBool ("the session wrote no interface file at " <> consumerInterface) hasConsumerInterface
        assertOnlyManifest workspace result "Mutable" =<< expectedManifest workspace session "Mutable" "Mutable.hs" "Mutable.hs"

{- | The output directory of a session with the plugin holds what the same session without the plugin writes, plus the mutable manifest and each module's rule attestation.
A temporary file that the manifest's write left behind would be one more file.
-}
atomicWriteTest :: Harness -> TestTree
atomicWriteTest harness =
    testCase "leaves the manifest and no temporary file of its write beside GHC's own outputs" . withWorkspace $ \plainWorkspace -> withWorkspace $ \workspace -> do
        let targets = [plumbing "Mutable.hs", plumbing "Consumer.hs"]
        plain <- compile harness (withPlugin plainWorkspace O0 [] targets){requestPlugin = WithoutPlugin}
        assertCompiled plain
        ghcOutputs <- relativeFilesBelow (workspaceOutput plainWorkspace)
        session <- writeSession workspace ["Mutable.hs"]
        result <- compile harness (withPlugin workspace O0 [sessionPath session] targets)
        assertCompiled result
        outputs <- relativeFilesBelow (workspaceOutput workspace)
        outputs @?= sort (["Mutable.hi" <> manifestSuffix, "Mutable.hi.infector-rules", "Consumer.hi.infector-rules"] <> ghcOutputs)
  where
    relativeFilesBelow :: FilePath -> IO [FilePath]
    relativeFilesBelow directory = map (makeRelative directory) <$> filesBelow directory

{- | The activation program compiles in two workspaces with other unit ids, with the module of its six sites mutable.
Each manifest names its own workspace's unit, and the two manifests list the same mutants, ids included, byte for byte.
The test compares the two written manifests with each other.
An id that depends on the unit thus fails it, even where the expected manifest of each workspace would hold that id too.
-}
unitIndependenceTest :: Harness -> TestTree
unitIndependenceTest harness =
    testCase "lists the same mutants, ids included, byte for byte, for one program compiled in two units" . withWorkspace $ \first -> withWorkspace $ \second -> do
        assertBool "the two workspaces share a unit id" (workspaceUnitId first /= workspaceUnitId second)
        one <- writtenManifest first
        other <- writtenManifest second
        memberLines "unit" one @?= [unitLine first]
        memberLines "unit" other @?= [unitLine second]
        length (filter ("\"id\": " `ByteString.isInfixOf`) (memberLines "mutants" one)) @?= length activationSites
        memberLines "mutants" other @?= memberLines "mutants" one
  where
    writtenManifest :: Workspace -> IO ByteString
    writtenManifest workspace = do
        (result, _) <- buildInstrumented harness workspace O0 activation ["Arithmetic.hs"]
        interface <- interfaceOf result "Arithmetic"
        ByteString.readFile (interface <> manifestSuffix)

    unitLine :: Workspace -> ByteString
    unitLine workspace = "  \"unit\": \"" <> Char8.pack (workspaceUnitId workspace) <> "\","

{- | The lines of the manifest's top-level member with this key, from the key's own line to the line before the next top-level key.
A top-level key stands two spaces deep, and every line inside a member's value stands deeper or closes the value.
-}
memberLines :: ByteString -> ByteString -> [ByteString]
memberLines key manifest = case break (opening `ByteString.isPrefixOf`) (Char8.lines manifest) of
    (_, keyLine : rest) -> keyLine : takeWhile (not . ("  \"" `ByteString.isPrefixOf`)) rest
    (_, []) -> []
  where
    opening :: ByteString
    opening = "  \"" <> key <> "\": "
