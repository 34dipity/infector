{- | Run a mutation testing campaign from a Haskell program.

The package's version bounds promise compatibility for the exports of this module alone.
-}
module Infector (
    -- * Running a campaign
    interpretProject,
    Program,
    runCampaignWithWrapper,
    runCampaignWithProofs,
    runCampaignWithGrouping,
    Grouping (..),

    -- * Options
    RunOptions (..),
    PluginLocation (..),
    UnitId (..),
    ReportRequest (..),
    MutantId,
    parseMutantId,
    renderMutantId,
    DigestRejection (..),

    -- * Outcomes
    RunOutcome (UsageFailed, HelpRequested, CampaignStopped, CampaignCompleted, CampaignInterrupted),
    UsageError,
    renderUsageError,
    CampaignFailure,
    renderCampaignFailure,
    InterruptingSignal (..),
    InterruptionPoint,

    -- * Results
    Summary,
    summarize,
    summaryCount,
    summaryScore,
    MutantStatus (..),
) where

import Infector.Adapter.CampaignInterpreter (interpretProject)
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignFailure (CampaignFailure, renderCampaignFailure)
import Infector.Core.CampaignProgram (Program)
import Infector.Core.CommandLine (
    PluginLocation (PluginLocation),
    ReportRequest (JsonReport, StrykerReport, reportDestination),
    RunOptions (RunOptions, optionMutant, optionMutatePackage, optionPlugin, optionReports, optionSince),
    UsageError,
    renderUsageError,
 )
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Quit, Terminate))
import Infector.Core.Pipeline (InterruptionPoint, RunOutcome (CampaignCompleted, CampaignInterrupted, CampaignStopped, HelpRequested, UsageFailed))
import Infector.Core.Result (
    MutantStatus (Duplicate, Equivalent, Ignored, Killed, NotActivated, NotReached, OutputLimit, Pending, Survived, Timeout),
    Summary,
    summarize,
    summaryCount,
    summaryScore,
 )
import Infector.Core.RunCampaign (Grouping (GroupDuplicates, MeasureIndividually), runCampaignWithGrouping, runCampaignWithProofs, runCampaignWithWrapper)
import Infector.Protocol.Digest (DigestRejection (EmptyDigest, NonHexadecimalCharacter, UppercaseDigit, WrongDigestLength))
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId, renderMutantId)
