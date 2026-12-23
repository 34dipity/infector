{-# LANGUAGE OverloadedStrings #-}

{- | Written forms that the traversal enters below a negation or a pragma, and notations that it lists as skipped regions.
The fixtures import the @template-haskell@ package, which a session exposes on request alone.
-}
module SkippedFormTests (skippedFormTests) where

import Control.Monad (filterM)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Harness.Session (Harness, Optimisation (O0), PluginUse (WithPlugin), compileWithPackages)
import Harness.Workspace (withWorkspace)
import Outcomes (assertCompiled)
import SwitchBuilds (activeEnvironment, instrumentedRequest, plainRequest, printing, programSession, runProgram, siteId)
import SwitchPrograms (Program (Program, programBaseline, programDirectory, programModules), Site (Site), Variant (PlusToMinus), activeLines, operatorAt)
import System.Directory (doesFileExist)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

skippedFormTests :: Harness -> TestTree
skippedFormTests harness =
    testGroup
        "skipped forms"
        [ testCase "prints the lines of the notations program without the plugin" . withWorkspace $ \workspace -> do
            present <- filterM (doesFileExist . (programDirectory notations </>)) (programModules notations)
            present @?= programModules notations
            compileWithPackages ["template-haskell"] harness (plainRequest workspace O0 notations) >>= assertCompiled
            run <- runProgram workspace []
            run @?= printing (programBaseline notations)
        , testCase "switches the plus sign below a negation and below a pragma" . withWorkspace $ \workspace -> do
            session <- programSession workspace notations (programModules notations)
            compileWithPackages ["template-haskell"] harness (instrumentedRequest WithPlugin workspace O0 notations session) >>= assertCompiled
            for_ enclosedPluses $ \site -> do
                mutant <- siteId site
                run <- runProgram workspace (activeEnvironment mutant)
                run @?= printing (activeLines notations site)
        ]

-- | A program with plus signs below a negation, a cost-center pragma, an unexpanded @do@ block, arrow notation, a quote, and a static form.
notations :: Program
notations = Program "fixtures/switch/notations" ["Main.hs", "Notations.hs"] ["negated: -7", "costed: 7", "paired: Just 7", "arrowed: 4", "shared: 7"]

-- | The plus signs that @Main@ holds below a negation and below a pragma, with the line that each switch changes.
enclosedPluses :: [Site]
enclosedPluses =
    [ Site "negated" PlusToMinus (operatorAt "Main.hs" PlusToMinus 9 19) ("negated" :| []) [(0, "negated: 1")]
    , Site "costed" PlusToMinus (operatorAt "Main.hs" PlusToMinus 12 34) ("costed" :| []) [(1, "costed: -1")]
    ]
