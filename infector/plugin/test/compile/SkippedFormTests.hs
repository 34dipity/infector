{-# LANGUAGE OverloadedStrings #-}

{- | Written forms that the traversal enters below a negation or a pragma, and notations that it lists as skipped regions.
The fixtures import the @template-haskell@ package, which a session exposes on request alone.
-}
module SkippedFormTests (skippedFormTests) where

import Control.Monad (filterM)
import Harness.Session (Harness, Optimisation (O0), compileWithPackages)
import Harness.Workspace (withWorkspace)
import Outcomes (assertCompiled)
import SwitchBuilds (plainRequest, printing, runProgram)
import SwitchPrograms (Program (Program, programBaseline, programDirectory, programModules))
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
        ]

-- | A program with plus signs below a negation, a cost centre pragma, an unexpanded @do@ block, arrow notation, a quote, and a static form.
notations :: Program
notations = Program "fixtures/switch/notations" ["Main.hs", "Notations.hs"] ["negated: -7", "costed: 7", "paired: Just 7", "arrowed: 4", "shared: 7"]
