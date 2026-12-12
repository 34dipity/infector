{-# LANGUAGE RoleAnnotations #-}

{- | The mutant phase as a state machine that asks for one run at a time and decides every mutant's status itself.
The adapter only makes the run that a step asks for and gives back that run's observation.
It never builds the input of @classifyMutant@ and never chooses a suite.
It can't reach the end past a run that it skipped, since the only way forward is the observation of the run that the step asked for.
It can still feed a false observation, which no type can prevent.
-}
module Infector.Core.MutantPhase (
    MutantPhase (..),
    startMutantPhase,
    decidedFrom,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Semigroup (Arg (Arg))
import Data.Text (Text)
import Infector.Core.Result (Classification (Decided, Undecided), MutantStatus, RunObservation, classifyMutant)
import Infector.Protocol.MutantIdentity (MutantId)

{- | One step of the mutant phase, whose runs carry a value of the caller's for each suite.
It has no 'Show' instance, since a step that asks for a run holds the continuation.
-}
type MutantPhase :: Type -> Type

type role MutantPhase representational
data MutantPhase suite
    = {- | Make the run of this mutant in the suite with this id and this value, and give its observation to the continuation, which gives the next step.
      The value is the one that the input gave for that mutant and that suite.
      -}
      RunNext MutantId Text suite (RunObservation -> MutantPhase suite)
    | -- | The phase decided this mutant's status, which the end holds too, and this is the next step.
      MutantDecided MutantId MutantStatus (MutantPhase suite)
    | -- | The phase ended with every mutant's status.
      PhaseComplete (Map MutantId MutantStatus)

{- | The first step of the mutant phase, given each of the campaign's mutants with its reaching suites from the baseline, each suite with a value of the caller's.

The phase runs the mutants in the ascending order of their ids, and each mutant in its reaching suites in the ascending order of their ids.
Each run carries the input's value for its mutant and its suite, so the caller never looks a suite up again.
After each run, @classifyMutant@ of the mutant's reach with the observations made so far decides whether the mutant leaves the phase.
A mutant leaves the phase once that classification decides it, so a killing run ends the mutant's remaining runs.
A mutant without a reaching suite leaves the phase as @not-reached@ without a run.
Each mutant leaves through one 'MutantDecided' with its status, after its last run and before the next mutant's first run.
The phase asks for no pair of a mutant and a suite twice and for no run of a suite outside a mutant's reach.
The end holds every mutant of the input with its status.
-}
startMutantPhase :: forall suite. Map MutantId (Map Text suite) -> MutantPhase suite
startMutantPhase reach = nextMutant (Map.toAscList reach) Map.empty
  where
    -- The step for the remaining mutants, given the statuses decided so far, where the input's map gives each mutant once.
    nextMutant :: [(MutantId, Map Text suite)] -> Map MutantId MutantStatus -> MutantPhase suite
    nextMutant remaining statuses = case remaining of
        [] -> PhaseComplete statuses
        (mutant, suites) : rest -> nextRun mutant (Map.fromDistinctAscList [(Arg suite value, Nothing) | (suite, value) <- Map.toAscList suites]) rest statuses

    {- The step for one mutant, whose reach holds each suite's id and value as one key with the suite's observation so far.
    The classification alone decides, and an undecided suite comes back with its value, so the phase looks nothing up.
    -}
    nextRun :: MutantId -> Map (Arg Text suite) (Maybe RunObservation) -> [(MutantId, Map Text suite)] -> Map MutantId MutantStatus -> MutantPhase suite
    nextRun mutant observed rest statuses = case classifyMutant observed of
        Decided status -> MutantDecided mutant status (nextMutant rest (Map.insert mutant status statuses))
        Undecided (key@(Arg suite value) :| _) -> RunNext mutant suite value (\observation -> nextRun mutant (Map.insert key (Just observation) observed) rest statuses)

{- | The mutants of this reach whose status these observations alone decide, so that the phase asks for no run of theirs that the observations lack.
Each has that status and the runs that the phase asks for, each suite's id with the input's value.
The phase of each mutant alone gives the runs that it asks for, since a mutant's runs follow from its own observations.
A mutant without a reaching suite needs no run, so it always belongs to them as @not-reached@ without a run.
-}
decidedFrom :: forall suite. (MutantId -> Text -> Maybe RunObservation) -> Map MutantId (Map Text suite) -> Map MutantId (MutantStatus, Map Text suite)
decidedFrom observed = Map.mapMaybeWithKey (\mutant suites -> decision Map.empty (startMutantPhase (Map.singleton mutant suites)))
  where
    decision :: Map Text suite -> MutantPhase suite -> Maybe (MutantStatus, Map Text suite)
    decision runs step = case step of
        RunNext mutant suite value continue -> decision (Map.insert suite value runs) . continue =<< observed mutant suite
        MutantDecided _ status _ -> Just (status, runs)
        PhaseComplete _ -> Nothing
