{- | The compile-based tests of the plugin, which run GHC in this process through the @ghc@ library.
The suite refuses to start unless it runs in the plugin package directory with the GHC that compiled it.
-}
module Main (main) where

import AbsorbedFailureTests (absorbedFailureTests)
import ActivationTests (activationTests)
import BaselineTests (baselineTests)
import BooleanProofTests (booleanProofTests)
import BooleanRegionTests (booleanRegionTests)
import CoverageTests (coverageTests)
import FatalFailureTests (fatalFailureTests)
import FixedSeed (fixedSeed)
import Harness.Session (newHarness)
import HarnessTests (harnessTests)
import LazinessTests (lazinessTests)
import ManifestTests (manifestTests)
import ModuleIdentityTests (moduleIdentityTests)
import NonCandidateTests (nonCandidateTests)
import ObservationTests (observationTests)
import OperatorGuideTests (operatorGuideTests)
import PluginIdentityTests (pluginIdentityTests)
import PositionTests (positionTests)
import RecompilationTests (recompilationTests)
import RejectionTests (rejectionTests)
import ReplacementTests (replacementTests)
import SeparateFormTests (separateFormTests)
import SkippedFormTests (skippedFormTests)
import SpliceTests (spliceTests)
import SweepTests (sweepTests)
import Test.Tasty (adjustOption, defaultMain, testGroup)
import TraceTests (traceTests)
import TraversalTests (traversalTests)
import UncoveredTests (uncoveredTests)
import ValidationExceptionTests (validationExceptionTests)

main :: IO ()
main = do
    harness <- newHarness
    booleanProofs <- booleanProofTests
    defaultMain . adjustOption fixedSeed $
        testGroup
            "infector-plugin compile"
            [ harnessTests harness
            , observationTests harness
            , baselineTests harness
            , coverageTests harness
            , booleanProofs
            , booleanRegionTests harness
            , manifestTests harness
            , moduleIdentityTests harness
            , fatalFailureTests harness
            , recompilationTests harness
            , pluginIdentityTests
            , operatorGuideTests
            , traversalTests harness
            , separateFormTests harness
            , activationTests harness
            , rejectionTests harness
            , positionTests harness
            , replacementTests harness
            , nonCandidateTests harness
            , spliceTests harness
            , skippedFormTests harness
            , validationExceptionTests harness
            , uncoveredTests harness
            , absorbedFailureTests harness
            , traceTests harness
            , lazinessTests harness
            , sweepTests harness
            ]
