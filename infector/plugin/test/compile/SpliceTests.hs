{- | Code that a splice or a quasi-quote generates, beside written code of the same module.
The fixtures import the @template-haskell@ package, which a session exposes on request alone.
-}
module SpliceTests (spliceTests) where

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

spliceTests :: Harness -> TestTree
spliceTests harness =
    testGroup
        "splices"
        [ testCase "prints the lines of the program without the plugin" . withWorkspace $ \workspace -> do
            present <- filterM (doesFileExist . (programDirectory splices </>)) (programModules splices)
            present @?= programModules splices
            compileWithPackages ["template-haskell"] harness (plainRequest workspace O0 splices) >>= assertCompiled
            run <- runProgram workspace []
            run @?= printing (programBaseline splices)
        ]

-- | A program whose module @Main@ holds written conditions beside splices and a quasi-quote, which generate conditions and plus signs.
splices :: Program
splices =
    Program
        "fixtures/switch/splices"
        ["Generators.hs", "Main.hs"]
        ["splice: 2", "quasi-quote: 2", "declaration splice: 2", "typed splice: 2", "untyped condition: 7", "typed condition: 7", "written: 'a'"]
