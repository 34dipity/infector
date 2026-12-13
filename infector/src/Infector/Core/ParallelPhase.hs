{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The mutant phase with overlapping runs, as a pure schedule that starts runs up to a limit and takes their completions in any order.
Each mutant follows the serial order of its reaching suites until @classifyMutant@ decides it.
The schedule fills free slots from the mutants in ascending order of their ids, with at most one run of each mutant in flight.
A mutant whose representative comes earlier waits for that representative's decision and starts no run before it.
-}
module Infector.Core.ParallelPhase (
    Attempt (..),
    Event (..),
    Schedule,
    startSchedule,
    completeRun,
    stopSchedule,
    holdsTimeout,
) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Semigroup (Arg (Arg))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Core.Result (Classification (Decided, Undecided), MutantStatus (Duplicate, Killed, Survived), RunEnding (TimedOut), RunObservation (runEnding), classifyMutant)
import Infector.Protocol.MutantIdentity (MutantId)

-- | How a run shares the machine with other runs.
type Attempt :: Type
data Attempt
    = -- | The run may overlap other runs, so its timeout waits for a confirmation.
      Shared
    | -- | The run's suite failed beside other runs, so the run overlaps no other run.
      Alone
    | -- | The run confirms a shared run's timeout and overlaps no other run.
      Confirming
    deriving stock (Eq, Show)

-- | One step that the schedule asks the campaign to take, in the order of the list that holds it.
type Event :: Type -> Type

type role Event representational
data Event suite
    = -- | Start the run of this mutant in the suite with this id and this value.
      Started MutantId Text suite Attempt
    | -- | The journal's record of this mutant in the suite with this id stands for its run.
      Reused MutantId Text
    | -- | The schedule decided this mutant's status.
      Concluded MutantId MutantStatus
    | -- | This mutant is a duplicate of that representative, whose conclusive status stands for its measurement.
      Duplicated MutantId MutantId
    deriving stock (Eq, Show)

{- | A mutant's observations so far, each suite's id with its value as one key, and the suites whose shared runs timed out.
A suite's timeout counts as an observation until the mutant needs its confirmation.
-}
type Chain :: Type -> Type

type role Chain nominal
data Chain suite = Chain (Map (Arg Text suite) (Maybe RunObservation)) (Set (Arg Text suite))

-- | A mutant's chain with the run that continues it.
type Next :: Type -> Type

type role Next nominal
data Next suite = Next (Chain suite) (Arg Text suite) Attempt

-- | The state of a schedule, which only its functions change.
type Schedule :: Type -> Type

type role Schedule nominal
data Schedule suite = Schedule
    { scheduleJobs :: Int
    , scheduleAlone :: Set Text
    , scheduleReused :: MutantId -> Text -> Maybe RunObservation
    , scheduleReady :: Map MutantId (Next suite)
    -- ^ The mutants whose next run waits for a slot.
    , scheduleRunning :: Map MutantId (Next suite)
    , scheduleWaiting :: Map MutantId [(MutantId, Map Text suite)]
    -- ^ Mutants wait for their representative in reverse ID order for constant-time insertion.
    , scheduleStatuses :: Map MutantId MutantStatus
    , scheduleStopped :: Bool
    }

-- | A change of the schedule with the events that it gives.
type Transition :: Type -> Type
type Transition suite = Schedule suite -> ([Event suite], Schedule suite)

{- | Build the initial schedule from the reach, the representatives, and the journal's observations.
The caller supplies a limit on runs in flight and the suites that need exclusive access.
The limit counts the runs in flight, never a run that a record stands for.
A mutant waits for its representative only when the representative's id is smaller and the reach holds it.
The representative's @killed@ or @survived@ status makes the mutant a duplicate, and any other status starts the mutant's chain.
A run of a suite that goes alone and a confirmation start only without other runs in flight, and no run starts beside them.
The schedule starts no later mutant before such a run, so the run never waits behind a later mutant.
-}
startSchedule :: forall suite. Int -> Set Text -> (MutantId -> Text -> Maybe RunObservation) -> Map MutantId MutantId -> Map MutantId (Map Text suite) -> ([Event suite], Schedule suite)
startSchedule jobs alone reused representatives reach = foldM enter (Schedule jobs alone reused Map.empty Map.empty Map.empty Map.empty False) (Map.toAscList reach) >>= launch
  where
    enter :: Schedule suite -> (MutantId, Map Text suite) -> ([Event suite], Schedule suite)
    enter schedule (mutant, suites) = case Map.lookup mutant representatives of
        Just representative
            | representative < mutant && Map.member representative reach -> case Map.lookup representative (scheduleStatuses schedule) of
                Just status -> release representative status schedule (mutant, suites)
                Nothing -> ([], schedule{scheduleWaiting = Map.insertWith (<>) representative [(mutant, suites)] (scheduleWaiting schedule)})
        _ -> begin mutant suites schedule

{- | The events after the run in flight of this mutant gave this observation.
A shared run's timeout waits for its confirmation, while the mutant's chain goes on as with any timeout.
A @killed@ verdict drops every pending confirmation.
Otherwise, the confirmations follow in ascending order of suite IDs once the chain ends.
A confirmation's observation replaces the timeout, so a confirmed timeout never runs again.
A mutant without a run in flight changes nothing.
-}
completeRun :: MutantId -> RunObservation -> Transition suite
completeRun mutant observation schedule = case Map.lookup mutant (scheduleRunning schedule) of
    Nothing -> ([], schedule)
    Just (Next (Chain observed held) key attempt) ->
        let marked = if holdsTimeout attempt observation then Set.insert key held else Set.delete key held
         in proceed mutant (Chain (Map.insert key (Just observation) observed) marked) schedule{scheduleRunning = Map.delete mutant (scheduleRunning schedule)} >>= launch

-- | The schedule that starts no further run and releases no waiting mutant, while its runs in flight still complete and decide.
stopSchedule :: Schedule suite -> Schedule suite
stopSchedule schedule = schedule{scheduleStopped = True}

-- | Whether a run's observation is a timeout that only a confirmation alone decides.
holdsTimeout :: Attempt -> RunObservation -> Bool
holdsTimeout attempt observation = attempt == Shared && runEnding observation == TimedOut

-- | The mutant's chain from the start, which takes its first steps at once.
begin :: MutantId -> Map Text suite -> Transition suite
begin mutant suites = proceed mutant (Chain (Map.fromDistinctAscList [(Arg suite value, Nothing) | (suite, value) <- Map.toAscList suites]) Set.empty)

-- | The mutant's chain from here, which takes each record in its way until a run or a decision.
proceed :: forall suite. MutantId -> Chain suite -> Transition suite
proceed mutant = go []
  where
    go :: [Event suite] -> Chain suite -> Transition suite
    go taken chain@(Chain observed held) schedule = case classifyMutant observed of
        Decided status
            | status /= Killed, Just key <- Set.lookupMin held -> (reverse taken, ready (Next chain key Confirming) schedule)
            | otherwise -> first (reverse taken <>) (conclude mutant status (Concluded mutant status) schedule)
        Undecided (key@(Arg suite _) :| _) -> case scheduleReused schedule mutant suite of
            Just observation -> go (Reused mutant suite : taken) (Chain (Map.insert key (Just observation) observed) held) schedule
            Nothing -> (reverse taken, ready (Next chain key (if Set.member suite (scheduleAlone schedule) then Alone else Shared)) schedule)

    ready :: Next suite -> Schedule suite -> Schedule suite
    ready next schedule
        | scheduleStopped schedule = schedule
        | otherwise = schedule{scheduleReady = Map.insert mutant next (scheduleReady schedule)}

-- | The mutant's decision, given by this event, and the release of each mutant that waits for it.
conclude :: MutantId -> MutantStatus -> Event suite -> Transition suite
conclude mutant status event schedule = first (event :) (foldM (release mutant status) settled waiting)
  where
    waiting = if scheduleStopped schedule then [] else reverse (Map.findWithDefault [] mutant (scheduleWaiting schedule))
    settled = schedule{scheduleStatuses = Map.insert mutant status (scheduleStatuses schedule), scheduleWaiting = Map.delete mutant (scheduleWaiting schedule)}

-- | Only a conclusive representative lets its dependent skip measurement.
release :: MutantId -> MutantStatus -> Schedule suite -> (MutantId, Map Text suite) -> ([Event suite], Schedule suite)
release representative status schedule (mutant, suites)
    | status `elem` [Killed, Survived] = conclude mutant Duplicate (Duplicated mutant representative) schedule
    | otherwise = begin mutant suites schedule

-- | The runs that start in free slots, from the waiting mutants in ascending order of their ids.
launch :: Transition suite
launch schedule = case Map.minViewWithKey (scheduleReady schedule) of
    Just ((mutant, next@(Next _ (Arg suite value) attempt)), rest)
        | not (scheduleStopped schedule)
        , Map.size running < scheduleJobs schedule
        , canStart attempt ->
            first (Started mutant suite value attempt :) (launch schedule{scheduleReady = rest, scheduleRunning = Map.insert mutant next running})
    _ -> ([], schedule)
  where
    running = scheduleRunning schedule

    -- An exclusive run is always the only one in flight.
    canStart attempt = case Map.lookupMin running of
        Nothing -> True
        Just (_, Next _ _ other) -> attempt == Shared && other == Shared
