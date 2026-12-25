{-# LANGUAGE OverloadedStrings #-}

{- | The traversal skips the builder of a pattern synonym with a derived name.
A plus sign in such a form appears nowhere in the manifest, neither as a mutant nor as a rejected candidate nor in a skipped region.
-}
module UncoveredTests (uncoveredTests) where

import Control.Monad (filterM)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifests)
import SwitchBuilds (activeEnvironment, buildInstrumented, moduleManifest, printing, runProgram, siteId)
import SwitchPrograms (
    Occurrence,
    Program (Program, programBaseline, programDirectory, programModules),
    Site (Site, siteOccurrence, siteVariant),
    Variant (PlusToMinus),
    activeLines,
    methodGuardRefusal,
    methodSites,
    mutantIdFor,
    mutantRecord,
    operatorAt,
    uncovered,
    uncoveredGuardRefusals,
    uncoveredModuleSites,
    uncoveredPluses,
    uncoveredSite,
 )
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase, (@?=))

uncoveredTests :: Harness -> TestTree
uncoveredTests harness = testGroup "uncovered forms" (manifestTest harness : passedOverTest harness : [behaviourTest harness optimisation | optimisation <- [minBound .. maxBound]])

{- | The manifest lists the two plus signs of the @rec@ statement as mutants, and it lists nothing for the other forms of the program.
Those forms are an unboxed sum, an implicit parameter binding, an @mdo@ block, the record of a field selection, and the expression of a view pattern.
A run with the id that a plus sign in one of those forms would have as a mutant prints the baseline, and each mutant of the @rec@ statement changes its line.
-}
passedOverTest :: Harness -> TestTree
passedOverTest harness =
    testCase "lists the plus signs of a rec statement and nothing for those of five forms that the traversal passes over" . withWorkspace $ \workspace -> do
        present <- filterM (doesFileExist . (programDirectory passedOver </>)) (programModules passedOver)
        present @?= programModules passedOver
        (result, session) <- buildInstrumented harness workspace O0 passedOver ["Main.hs"]
        plain <- runProgram workspace []
        plain @?= printing (programBaseline passedOver)
        mutants <- traverse mutantRecord recursiveSites
        expected <- moduleManifest workspace session passedOver "Main" "Main.hs" mutants []
        assertOnlyManifests workspace result [("Main", expected)]
        for_ passedOverPluses $ \(form, occurrence) -> do
            mutant <- mutantIdFor PlusToMinus occurrence
            run <- runProgram workspace (activeEnvironment mutant)
            assertEqual ("the run with the id of the plus sign in " <> form) (printing (programBaseline passedOver)) run
        for_ recursiveSites $ \site -> do
            mutant <- siteId site
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines passedOver site)

{- | A program with a plus sign in each form that the traversal passes over, and with two in a @rec@ statement of a @do@ block.
The forms are an unboxed sum, an implicit parameter binding, an @mdo@ block, the record of a field selection, and the expression of a view pattern.
-}
passedOver :: Program
passedOver = Program "fixtures/switch/passed-over" ["Main.hs"] ["unboxed sum: 2", "implicit parameter: 2", "rec statement: Just 4", "mdo block: Just 4", "field selection: 2", "view pattern: 2"]

-- | The plus signs of the @rec@ statement, which the traversal reaches through GHC's expansion of the @do@ block.
recursiveSites :: [Site]
recursiveSites =
    [ Site "the local binding of the rec statement" PlusToMinus (operatorAt "Main.hs" PlusToMinus 19 19) ("recursive" :| ["b"]) [(2, "rec statement: Just 0")]
    , Site "the bound expression of the rec statement" PlusToMinus (operatorAt "Main.hs" PlusToMinus 20 22) ("recursive" :| []) [(2, "rec statement: Just 2")]
    ]

-- | The plus signs of 'passedOver' in forms that the traversal passes over, each with the name of its form.
passedOverPluses :: [(String, Occurrence)]
passedOverPluses =
    [ ("an unboxed sum", operatorAt "Main.hs" PlusToMinus 10 22)
    , ("an implicit parameter binding", operatorAt "Main.hs" PlusToMinus 15 28)
    , ("the bound expression of an mdo block", operatorAt "Main.hs" PlusToMinus 25 18)
    , ("the local binding of an mdo block", operatorAt "Main.hs" PlusToMinus 26 15)
    , ("the record of a field selection", operatorAt "Main.hs" PlusToMinus 32 22)
    , ("the expression of a view pattern", operatorAt "Main.hs" PlusToMinus 35 18)
    ]

-- | The files of the program that every session of these tests makes mutable.
mutableFiles :: [FilePath]
mutableFiles = ["MethodDispatch.hs", "Synonym.hs", "Uncovered.hs"]

{- | A run without a variable prints the baseline, and so does a run with each id that a plus sign outside the traversal would have as a mutant.
A run with the accepted site's id then changes that site's line alone.
-}
behaviourTest :: Harness -> Optimisation -> TestTree
behaviourTest harness optimisation =
    testCase ("never switches a plus sign outside the traversal, while the accepted one switches when active, at " <> show optimisation) . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace optimisation uncovered mutableFiles
        plain <- runProgram workspace []
        plain @?= printing (programBaseline uncovered)
        for_ uncoveredPluses $ \(form, occurrence) -> do
            mutant <- mutantIdFor PlusToMinus occurrence
            run <- runProgram workspace (activeEnvironment mutant)
            assertEqual ("the run with the id of the plus sign in " <> form) (printing (programBaseline uncovered)) run
        mutant <- mutantIdFor (siteVariant uncoveredSite) (siteOccurrence uncoveredSite)
        active <- runProgram workspace (activeEnvironment mutant)
        active @?= printing (activeLines uncovered uncoveredSite)

{- | The method and expression fixtures list their accepted sites, and the manifest of @Synonym@ lists no mutant.
Neither lists a rejected candidate or a skipped region.
-}
manifestTest :: Harness -> TestTree
manifestTest harness =
    testCase "attributes written method bodies to their class or instance" . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 uncovered mutableFiles
        mutants <- traverse mutantRecord uncoveredModuleSites
        methods <- traverse mutantRecord methodSites
        refused <- sequence uncoveredGuardRefusals
        methodRefused <- methodGuardRefusal
        dispatch <- moduleManifest workspace session uncovered "MethodDispatch" "MethodDispatch.hs" methods [methodRefused]
        synonym <- moduleManifest workspace session uncovered "Synonym" "Synonym.hs" [] []
        accepted <- moduleManifest workspace session uncovered "Uncovered" "Uncovered.hs" mutants refused
        assertOnlyManifests workspace result [("MethodDispatch", dispatch), ("Synonym", synonym), ("Uncovered", accepted)]
