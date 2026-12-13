{-# LANGUAGE DerivingStrategies #-}

-- | The exit statuses of @infector@ as one closed set, the status of a completed campaign, and how the process ends with a status.
module Infector.Core.ExitStatus (
    ExitStatus (..),
    exitStatusCode,
    completedExitStatus,
    ScoreComparison (..),
    compareScore,
    scoredExitStatus,
    ProcessPlace (..),
    processPlace,
    ProcessEnd (..),
    processEnd,
) where

import Control.Applicative ((<|>))
import Data.Kind (Type)
import Infector.Core.CommandLine (MinimumScore, minimumScoreFraction)
import Infector.Core.Interruption (InterruptingSignal, signalNumber)
import Infector.Core.Result (MutantStatus (NotActivated, NotReached, OutputLimit, Survived, Timeout), Summary, summaryCount, summaryScore)

-- | How a run of @infector@ ends.
type ExitStatus :: Type
data ExitStatus
    = -- | The campaign passed with no inconclusive results.
      GatePassed
    | -- | The score fell short of the required threshold.
      UndetectedMutants
    | -- | The score passed or had no data, but an inconclusive result remains.
      InconclusiveResults
    | -- | The baseline failed or proved unstable.
      BaselineFailed
    | -- | The instrumented build failed.
      BuildFailed
    | -- | An error of the environment or of @infector@ itself stopped the campaign.
      InfrastructureError
    | -- | The command line was wrong.
      UsageError
    | {- | This signal interrupted the campaign, and the same command continues it from the journal.
      The process ends by the signal itself, so a shell reports 128 plus the signal's number, as 'processEnd' says.
      -}
      Interrupted InterruptingSignal
    deriving stock (Eq, Show)

-- | The status that the process ends with: 0, 1, 2, 3, 4, 5, 64, and 128 plus the signal's number, in the order of the constructors.
exitStatusCode :: ExitStatus -> Int
exitStatusCode status = case status of
    GatePassed -> 0
    UndetectedMutants -> 1
    InconclusiveResults -> 2
    BaselineFailed -> 3
    BuildFailed -> 4
    InfrastructureError -> 5
    UsageError -> 64
    Interrupted signal -> 128 + signalNumber signal

{- | The status of a completed campaign, from the counts of its results.
A @survived@ or a @not-reached@ mutant gives 'UndetectedMutants', also beside inconclusive results.
Otherwise a @not-activated@, @timeout@, or @output-limit@ result gives 'InconclusiveResults'.
Otherwise the status is 'GatePassed', which covers a campaign without mutants and a campaign of @killed@ and @ignored@ mutants alone.
Use 'scoredExitStatus' for an explicit threshold.
-}
completedExitStatus :: Summary -> ExitStatus
completedExitStatus summary
    | any (present summary) [Survived, NotReached] = UndetectedMutants
    | inconclusive summary = InconclusiveResults
    | otherwise = GatePassed

-- | Whether a @not-activated@, @timeout@, or @output-limit@ result remains.
inconclusive :: Summary -> Bool
inconclusive summary = any (present summary) [NotActivated, Timeout, OutputLimit]

present :: Summary -> MutantStatus -> Bool
present summary status = summaryCount status summary > 0

-- | How the exact score compares with the threshold.
type ScoreComparison :: Type
data ScoreComparison
    = -- | The denominator is zero.
      NoScoreData
    | MeetsMinimum
    | FallsBelowMinimum
    deriving stock (Eq, Show)

{- | Compare the score @k / n@ with a threshold of @a / b@ expressed as a percentage.
For positive @n@, both products use 'Integer' to avoid overflow and rounding.
-}
compareScore :: MinimumScore -> Summary -> ScoreComparison
compareScore threshold summary
    | counted == 0 = NoScoreData
    | 100 * toInteger kills * scale >= numerator * toInteger counted = MeetsMinimum
    | otherwise = FallsBelowMinimum
  where
    (kills, counted) = summaryScore summary
    (numerator, scale) = minimumScoreFraction threshold

{- | Apply the threshold to a completed campaign.
A score that falls short takes precedence over inconclusive results.
Without score data, keep the default status.
-}
scoredExitStatus :: MinimumScore -> Summary -> ExitStatus
scoredExitStatus threshold summary = case compareScore threshold summary of
    NoScoreData -> completedExitStatus summary
    FallsBelowMinimum -> UndetectedMutants
    MeetsMinimum
        | inconclusive summary -> InconclusiveResults
        | otherwise -> GatePassed

-- | Which process the process is in its PID namespace.
type ProcessPlace :: Type
data ProcessPlace
    = -- | Process 1, which the kernel never ends by a signal of its own whose action is the default.
      FirstProcess
    | AnyOtherProcess
    deriving stock (Eq, Show)

-- | The place of the process with this process id.
processPlace :: Int -> ProcessPlace
processPlace processId = if processId == 1 then FirstProcess else AnyOtherProcess

-- | How the process ends.
type ProcessEnd :: Type
data ProcessEnd
    = -- | It exits with this status.
      ExitWithStatus Int
    | -- | It ends by this signal's default action, so a shell reports 128 plus the signal's number.
      EndBySignal InterruptingSignal
    deriving stock (Eq, Show)

{- | How the process ends with this status, given its place and the signal that it recorded, if any.
An interrupted campaign ends by its signal.
A run that recorded a signal after its last request that waits writes the lines and the reports of its status and then ends by that signal too.
Process 1 exits with 128 plus the signal's number instead, since that signal would leave it running.
-}
processEnd :: ProcessPlace -> Maybe InterruptingSignal -> ExitStatus -> ProcessEnd
processEnd place recorded status = case (place, interruptedBy status <|> recorded) of
    (_, Nothing) -> ExitWithStatus (exitStatusCode status)
    (AnyOtherProcess, Just signal) -> EndBySignal signal
    (FirstProcess, Just signal) -> ExitWithStatus (exitStatusCode (Interrupted signal))
  where
    interruptedBy :: ExitStatus -> Maybe InterruptingSignal
    interruptedBy current = case current of
        Interrupted signal -> Just signal
        _ -> Nothing
