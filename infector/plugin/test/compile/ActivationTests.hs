{-# LANGUAGE OverloadedStrings #-}

{- | Activation of each mutant of the activation fixture at @-O0@ and @-O1@.
The fixture's other module inlines one mutated function at @-O1@, calls a function with a @Num@ constraint at two types, and holds two sites in one function.
-}
module ActivationTests (activationTests) where

import Data.Foldable (for_)
import Data.Text qualified as Text
import Harness.Session (CompileRequest (requestCoreDump), Harness, Optimisation (O0, O1), PluginUse (WithPlugin), compile, simplifiedCore)
import Harness.Workspace (withWorkspace)
import Outcomes (assertCompiled)
import PluginSessions (assertOnlyManifest)
import PrimitiveNames (primitiveDuplication, stringDecoding)
import SwitchBuilds (activeEnvironment, buildInstrumented, instrumentedRequest, moduleManifest, printing, programSession, runProgram, siteId)
import SwitchPrograms (
    Program (Program, programBaseline, programDirectory),
    Site (siteDescription, siteOccurrence, siteVariant),
    Variant (MinusToPlus, PlusToMinus),
    activation,
    activationSites,
    activeLines,
    inlinedSite,
    mutantIdFor,
    mutantRecord,
    operatorAt,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, (@?=))

activationTests :: Harness -> TestTree
activationTests harness =
    testGroup
        "activation"
        ( [manifestTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [siteTest harness optimisation site | optimisation <- [minBound .. maxBound], site <- activationSites]
            <> [inertValueTest harness "an id that no mutant has" "0123456789abcdef", inertValueTest harness "an empty value" ""]
            <> [inliningTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [sharedProbeTest harness, literalOffsetTest harness]
        )

literalOffsetTest :: Harness -> TestTree
literalOffsetTest harness = testCase "selects the signed literal in Core and wraps each active machine operation at its endpoints" . withWorkspace $ \workspace -> do
    let directory :: FilePath
        directory = "fixtures/switch/offsets"
        program = Program directory ["Offsets.hs", "Main.hs"] []
        result :: (Int -> Int) -> (Word -> Word) -> [String]
        result signed unsigned = [show (signed maxBound, signed minBound, unsigned minBound, unsigned maxBound)]
    session <- programSession workspace program ["Offsets.hs"]
    let request = (instrumentedRequest WithPlugin workspace O1 program session){requestCoreDump = True}
    assertCompiled =<< compile harness request
    plus <- mutantIdFor PlusToMinus (operatorAt "Offsets.hs" PlusToMinus 4 11)
    minus <- mutantIdFor MinusToPlus (operatorAt "Offsets.hs" MinusToPlus 7 11)
    for_ [([], result (+ 7) (subtract 9)), (activeEnvironment plus, result (subtract 7) (subtract 9)), (activeEnvironment minus, result (+ 7) (+ 9))] $ \(environment, expected) ->
        runProgram workspace environment >>= (@?= printing expected)
    core <- simplifiedCore request (directory </> "Offsets.hs")
    for_ ["-7#", Text.pack (show (negate (9 :: Word))) <> "##"] $ \offset ->
        assertBool ("expected the selected machine literal " <> Text.unpack offset) (offset `Text.isInfixOf` core)

sharedProbeTest :: Harness -> TestTree
sharedProbeTest harness =
    testCase "shares the IO runner and id decoding across six optimized guards" . withWorkspace $ \workspace -> do
        session <- programSession workspace activation ["Arithmetic.hs"]
        let request = (instrumentedRequest WithPlugin workspace O1 activation session){requestCoreDump = True}
        result <- compile harness request
        assertCompiled result
        core <- simplifiedCore request (programDirectory activation </> "Arithmetic.hs")
        Text.count primitiveDuplication core @?= 1
        let decoders = Text.count stringDecoding core
        assertBool ("expected at most one decoder for mutant ids and two for environment names, found " <> show decoders) (decoders <= 3)

{- | At @-O1@, the simplified Core of @Main@ names the guard of the @INLINE@ function's mutant, because @Main@ inlines the function together with its switch.
At @-O0@, the interface carries no unfolding, so the Core of @Main@ names no guard of that mutant, which is the control.
-}
inliningTest :: Harness -> Optimisation -> TestTree
inliningTest harness optimisation =
    testCase ("observes in the Core of the other module whether it inlines the INLINE function's switch, at " <> show optimisation) . withWorkspace $ \workspace -> do
        session <- programSession workspace activation ["Arithmetic.hs"]
        let request = (instrumentedRequest WithPlugin workspace optimisation activation session){requestCoreDump = True}
        result <- compile harness request
        assertCompiled result
        guard <- ("$infector_g_" <>) <$> siteId inlinedSite
        core <- simplifiedCore request (programDirectory activation </> "Main.hs")
        assertEqual ("whether the simplified Core of Main names " <> guard <> ", which is:\n" <> Text.unpack core) (optimisation == O1) (Text.pack guard `Text.isInfixOf` core)

-- | The manifest of @Arithmetic@ lists its six mutants, the same at both optimisation levels.
manifestTest :: Harness -> Optimisation -> TestTree
manifestTest harness optimisation =
    testCase ("lists the six mutants of the activation fixture at " <> show optimisation) . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace optimisation activation ["Arithmetic.hs"]
        mutants <- traverse mutantRecord activationSites
        assertOnlyManifest workspace result "Arithmetic" =<< moduleManifest workspace session activation "Arithmetic" "Arithmetic.hs" mutants []

{- | The executable with the site's id in @INFECTOR_ACTIVE@ prints the lines that the site decides with the other operator and every other line unchanged.
The site under the @Num@ constraint decides two lines, its uses at @Int@ and at @Double@.
-}
siteTest :: Harness -> Optimisation -> Site -> TestTree
siteTest harness optimisation site =
    testCase ("switches " <> siteDescription site <> " alone at " <> show optimisation) . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace optimisation activation ["Arithmetic.hs"]
        mutant <- mutantIdFor (siteVariant site) (siteOccurrence site)
        run <- runProgram workspace (activeEnvironment mutant)
        run @?= printing (activeLines activation site)

{- | The executable with this value in @INFECTOR_ACTIVE@ prints its baseline, and the same executable with a mutant's id switches that mutant's site.
The test first makes sure that the value is no mutant's id.
-}
inertValueTest :: Harness -> String -> String -> TestTree
inertValueTest harness description value =
    testCase ("changes nothing for " <> description <> " in INFECTOR_ACTIVE, while a mutant's id switches its site") . withWorkspace $ \workspace -> do
        ids <- traverse (\site -> mutantIdFor (siteVariant site) (siteOccurrence site)) activationSites
        assertBool ("the test's value is the id of a mutant: " <> value) (value `notElem` ids)
        _ <- buildInstrumented harness workspace O0 activation ["Arithmetic.hs"]
        inert <- runProgram workspace (activeEnvironment value)
        inert @?= printing (programBaseline activation)
        for_ (zip activationSites ids) $ \(site, mutant) -> do
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines activation site)
