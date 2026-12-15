{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The result of a mutant, decided from the runs of the suites that reached it, and the count of each result over a campaign.
The functions are pure, so the runs arrive as observations that the execution engine made.
-}
module Infector.Core.Result (
    MutantStatus (..),
    renderMutantStatus,
    RunEnding (..),
    Witness (..),
    RunObservation (..),
    observationStatus,
    Classification (..),
    classifyMutant,
    Summary,
    summarize,
    summaryCount,
    summaryScore,
) where

import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

-- | The result of one mutant.
type MutantStatus :: Type
data MutantStatus
    = -- | A suite failed in a run where the mutant activated.
      Killed
    | -- | The mutant activated and every reaching suite passed.
      Survived
    | -- | No suite evaluated the mutant's guard during the baseline.
      NotReached
    | -- | The guard never became true in the mutant's own runs.
      NotActivated
    | -- | A run exceeded its deadline.
      Timeout
    | -- | The captured output of a run exceeded its cap.
      OutputLimit
    | -- | An in-source directive suppressed the mutant with its mandatory reason.
      Ignored
    | -- | The original and edited programs have equal results and demand.
      Equivalent
    | -- | Another selected ID represents the same edit and has a conclusive measurement.
      Duplicate
    | -- | A signal interrupted the campaign before it decided the mutant, so the same command measures it later.
      Pending
    deriving stock (Bounded, Enum, Eq, Ord, Show)

{- | Render the status field of a native report.
The summary of a report names each counter by the same text.
-}
renderMutantStatus :: MutantStatus -> Text
renderMutantStatus status = case status of
    Killed -> "killed"
    Survived -> "survived"
    NotReached -> "not-reached"
    NotActivated -> "not-activated"
    Timeout -> "timeout"
    OutputLimit -> "output-limit"
    Ignored -> "ignored"
    Equivalent -> "equivalent"
    Duplicate -> "duplicate"
    Pending -> "pending"

-- | How one run of a suite ended.
type RunEnding :: Type
data RunEnding
    = -- | The suite exited with status 0.
      Passed
    | -- | The suite exited with another status or died of a signal.
      Failed
    | -- | The run exceeded its deadline.
      TimedOut
    | -- | The captured output of the run exceeded its cap.
      ExceededOutputLimit
    deriving stock (Bounded, Enum, Eq, Show)

-- | Whether a run proved that the mutant activated.
type Witness :: Type
data Witness
    = -- | The trace directory held the mutant's file after the run in which the mutant was active.
      Witnessed
    | -- | The trace directory held no such file.
      Unwitnessed
    deriving stock (Bounded, Enum, Eq, Show)

-- | What the execution engine saw of one run of one suite with the mutant active.
type RunObservation :: Type
data RunObservation = RunObservation
    { runEnding :: RunEnding
    , runWitness :: Witness
    }
    deriving stock (Eq, Show)

-- | The result of a mutant, or the suites whose runs it still needs.
type Classification :: Type -> Type

type role Classification representational
data Classification suite
    = Decided MutantStatus
    | -- | No suite killed the mutant, and these suites, in ascending order, have no run yet.
      Undecided (NonEmpty suite)
    deriving stock (Eq, Show)

{- | Decides the result of a mutant from the suites that reached it in the baseline, each with its run when that run exists.

The verdict of one run follows its ending and its witness.
A failed run with a witness is @killed@.
A run that timed out is @timeout@, and a run that exceeded the output limit is @output-limit@, whatever its witness.
A passed or failed run without a witness is @not-activated@.
A passed run with a witness is @survived@.

A mutant without a reaching suite is 'NotReached'.
One @killed@ verdict decides 'Killed', also while other suites have no run.
Otherwise a suite without a run leaves the mutant 'Undecided' with exactly the suites without a run, in ascending order.
Otherwise the strongest verdict decides, in the order @timeout@, @output-limit@, @not-activated@, @survived@.
The result is never 'Ignored', and never 'NotReached' when a suite reached the mutant.
-}
classifyMutant :: forall suite. Map suite (Maybe RunObservation) -> Classification suite
classifyMutant observations
    | KilledRun `elem` verdicts = Decided Killed
    | Just suites <- nonEmpty missing = Undecided suites
    | Just runs <- nonEmpty verdicts = Decided (verdictStatus (maximum runs))
    -- Without a missing run and without a verdict, no suite reached the mutant.
    | otherwise = Decided NotReached
  where
    missing :: [suite]
    missing = [suite | (suite, Nothing) <- Map.toAscList observations]

    verdicts :: [RunVerdict]
    verdicts = [runVerdict run | Just run <- Map.elems observations]

-- | The verdict of one run, in ascending order of strength, so that the strongest verdict of a mutant's runs decides.
type RunVerdict :: Type
data RunVerdict
    = SurvivedRun
    | NotActivatedRun
    | OutputLimitRun
    | TimeoutRun
    | KilledRun
    deriving stock (Eq, Ord)

runVerdict :: RunObservation -> RunVerdict
runVerdict (RunObservation ending witness) = case (ending, witness) of
    (Failed, Witnessed) -> KilledRun
    (TimedOut, _) -> TimeoutRun
    (ExceededOutputLimit, _) -> OutputLimitRun
    (Passed, Unwitnessed) -> NotActivatedRun
    (Failed, Unwitnessed) -> NotActivatedRun
    (Passed, Witnessed) -> SurvivedRun

verdictStatus :: RunVerdict -> MutantStatus
verdictStatus verdict = case verdict of
    SurvivedRun -> Survived
    NotActivatedRun -> NotActivated
    OutputLimitRun -> OutputLimit
    TimeoutRun -> Timeout
    KilledRun -> Killed

-- | The result of this suite's own execution.
observationStatus :: RunObservation -> MutantStatus
observationStatus = verdictStatus . runVerdict

-- | The number of mutants with each status.
type Summary :: Type
data Summary = Summary
    { summaryKilled :: Int
    , summarySurvived :: Int
    , summaryNotReached :: Int
    , summaryNotActivated :: Int
    , summaryTimeout :: Int
    , summaryOutputLimit :: Int
    , summaryIgnored :: Int
    , summaryEquivalent :: Int
    , summaryDuplicate :: Int
    , summaryPending :: Int
    }
    deriving stock (Eq, Show)

-- | Counts the statuses, so the counters add up to the number of statuses.
summarize :: (Foldable f) => f MutantStatus -> Summary
summarize statuses =
    Summary
        { summaryKilled = count Killed
        , summarySurvived = count Survived
        , summaryNotReached = count NotReached
        , summaryNotActivated = count NotActivated
        , summaryTimeout = count Timeout
        , summaryOutputLimit = count OutputLimit
        , summaryIgnored = count Ignored
        , summaryEquivalent = count Equivalent
        , summaryDuplicate = count Duplicate
        , summaryPending = count Pending
        }
  where
    count :: MutantStatus -> Int
    count status = length (filter (== status) (toList statuses))

-- | The number of mutants with this status.
summaryCount :: MutantStatus -> Summary -> Int
summaryCount status summary = case status of
    Killed -> summaryKilled summary
    Survived -> summarySurvived summary
    NotReached -> summaryNotReached summary
    NotActivated -> summaryNotActivated summary
    Timeout -> summaryTimeout summary
    OutputLimit -> summaryOutputLimit summary
    Ignored -> summaryIgnored summary
    Equivalent -> summaryEquivalent summary
    Duplicate -> summaryDuplicate summary
    Pending -> summaryPending summary

{- | The score counts kills over killed, surviving, and unreached mutants.
A zero denominator means no data.
-}
summaryScore :: Summary -> (Int, Int)
summaryScore summary = (summaryKilled summary, summaryKilled summary + summarySurvived summary + summaryNotReached summary)
