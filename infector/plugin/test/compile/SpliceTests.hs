{- | Code that a splice or a quasi-quote generates, beside written code of the same module.
The fixtures import the @template-haskell@ package, which a session exposes on request alone.
-}
module SpliceTests (spliceTests) where

import Harness.Session (Harness, Optimisation (O0), compileWithPackages)
import Harness.Workspace (withWorkspace)
import Outcomes (assertCompiled)
import SwitchBuilds (plainRequest)
import SwitchPrograms (notCandidates)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

spliceTests :: Harness -> TestTree
spliceTests harness =
    testGroup
        "splices"
        [ testCase "compiles a program in a session that exposes the template-haskell package" . withWorkspace $ \workspace ->
            compileWithPackages ["template-haskell"] harness (plainRequest workspace O0 notCandidates) >>= assertCompiled
        ]
