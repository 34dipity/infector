-- | The fast tests of the command-line tool's pure core.
module Main (main) where

import BaselineReachTests (baselineReachTests)
import BuildPlanTests (buildPlanTests)
import CabalInvocationTests (cabalInvocationTests)
import CampaignFailureTests (campaignFailureTests)
import CampaignMutantsTests (campaignMutantsTests)
import CampaignProgramTests (campaignProgramTests)
import CampaignProperties (campaignProperties)
import CampaignReportTests (campaignReportTests)
import CampaignScenarioTests (campaignScenarioTests)
import CampaignTests (campaignTests)
import CaptureFileTests (captureFileTests)
import CaptureProtocolTests (captureProtocolTests)
import CaptureWrapperTests (captureWrapperTests)
import CommandLineTests (commandLineTests)
import DigestTests (digestTests)
import EnvironmentCaptureProperties (environmentCaptureProperties)
import EnvironmentCaptureTests (environmentCaptureTests)
import ExitStatusTests (exitStatusTests)
import FingerprintDigestTests (fingerprintDigestTests)
import FixedSeed (fixedSeed)
import InertTextTests (inertTextTests)
import ManifestFileTests (manifestFileTests)
import ManifestTests (manifestTests)
import MutableSourcesTests (mutableSourcesTests)
import MutantIdentityTests (mutantIdentityTests)
import MutantPhaseTests (mutantPhaseTests)
import PipelineTests (pipelineTests)
import ReasonCodeTests (reasonCodeTests)
import RelativeSourcePathTests (relativeSourcePathTests)
import ReportProperties (reportProperties)
import ReportTests (reportTests)
import ResultTests (resultTests)
import SessionTests (sessionTests)
import SourceTextTests (sourceTextTests)
import SuiteRunTests (suiteRunTests)
import SuiteSetupTests (suiteSetupTests)
import Test.Tasty (adjustOption, defaultMain, testGroup)
import ToolchainTests (toolchainTests)
import WorkspaceTests (workspaceTests)

main :: IO ()
main =
    defaultMain . adjustOption fixedSeed $
        testGroup "infector" [publicProtocol, manifestFileTests, buildPlanTests, mutableSourcesTests, cabalInvocationTests, resultTests, exitStatusTests, reportTests, reportProperties, captureProtocolTests, environmentCaptureTests, environmentCaptureProperties, captureFileTests, captureWrapperTests, commandLineTests, suiteRunTests, campaignFailureTests, campaignTests, suiteSetupTests, campaignMutantsTests, baselineReachTests, campaignReportTests, workspaceTests, mutantPhaseTests, pipelineTests, inertTextTests, campaignProgramTests, campaignScenarioTests, campaignProperties, toolchainTests]
  where
    publicProtocol = testGroup "public protocol" [digestTests, fingerprintDigestTests, mutantIdentityTests, relativeSourcePathTests, sessionTests, manifestTests, reasonCodeTests, sourceTextTests]
