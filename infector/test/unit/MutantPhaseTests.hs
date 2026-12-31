{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The mutant phase as a state machine, driven by an oracle of observations with a bound on its runs.
The properties compare the phase with the reach and with the model of its order, so a phase that ends at once can't pass them.
-}
module MutantPhaseTests (mutantPhaseTests) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, PropertyT, annotate, assert, cover, evalEither, failure, forAll, property, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.MutantPhase (MutantPhase (MutantDecided, PhaseComplete, RunNext), decidedFrom, startMutantPhase)
import Infector.Core.ParallelPhase (Attempt (Alone, Confirming, Shared), Event (Concluded, Duplicated, Reused, Started), Schedule, completeRun, startSchedule, stopSchedule)
import Infector.Core.Result (
    Classification (Decided, Undecided),
    MutantStatus (Duplicate, Killed, NotActivated, NotReached, Survived, Timeout),
    RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut),
    RunObservation (RunObservation, runEnding),
    Witness (Unwitnessed, Witnessed),
    classifyMutant,
 )
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

mutantPhaseTests :: TestTree
mutantPhaseTests =
    testGroup
        "mutant phase"
        [ testCase "ends at once with no status for no mutant" $
            drive 5 (const passedWithWitness) (phaseOf Map.empty) @?= Right ([], [])
        , testCase "runs one mutant in its one suite and ends it survived" $ do
            mutant <- mutantId 1
            drive 5 (const passedWithWitness) (phaseOf (Map.singleton mutant (Set.singleton "pkg:test:a"))) @?= Right ([(mutant, "pkg:test:a")], [(mutant, Survived)])
        , testCase "stops a mutant after a kill in the first of its three suites" $ do
            mutant <- mutantId 1
            drive 5 (const failedWithWitness) (phaseOf (Map.singleton mutant (Set.fromList ["pkg:test:c", "pkg:test:a", "pkg:test:b"]))) @?= Right ([(mutant, "pkg:test:a")], [(mutant, Killed)])
        , testCase "ends a mutant without a reaching suite not-reached without a run" $ do
            mutant <- mutantId 1
            drive 5 (const passedWithWitness) (phaseOf (Map.singleton mutant Set.empty)) @?= Right ([], [(mutant, NotReached)])
        , testCase "runs the mutants in ascending order of their ids and each in its suites in ascending order" $ do
            later <- mutantId 2
            earlier <- mutantId 1
            drive 9 (const passedWithWitness) (phaseOf (Map.fromList [(later, Set.fromList ["pkg:test:b", "pkg:test:a"]), (earlier, Set.singleton "pkg:test:c")]))
                @?= Right ([(earlier, "pkg:test:c"), (later, "pkg:test:a"), (later, "pkg:test:b")], [(earlier, Survived), (later, Survived)])
        , testCase "announces a mutant without a reaching suite as not-reached before the next mutant's first run" $ do
            earlier <- mutantId 1
            later <- mutantId 2
            steps 5 (const failedWithWitness) (phaseOf (Map.fromList [(earlier, Set.empty), (later, Set.singleton "pkg:test:a")]))
                @?= Right ([Announced earlier NotReached, Ran (later, "pkg:test:a"), Announced later Killed], [(earlier, NotReached), (later, Killed)])
        , testProperty "asks only for runs of the reach, decides every mutant as the classification does, and follows the model's order" (withTests 300 (property phase))
        , testProperty "announces every mutant once with the status that the end holds, after its last run and before the next mutant's first run" (withTests 300 (property announcements))
        , testProperty "gives each requested run the input's value for that mutant and that suite" (withTests 300 (property values))
        , testCase "takes a mutant as decided by observations that hold a kill in its first suite with its status and that run, and not by observations that lack its first suite" $ do
            killed <- mutantId 1
            lacking <- mutantId 2
            unreached <- mutantId 3
            let reach :: Map MutantId (Map Text Text)
                reach = Map.fromList [(killed, Map.fromSet id (Set.fromList ["pkg:test:a", "pkg:test:b"])), (lacking, Map.fromSet id (Set.fromList ["pkg:test:a", "pkg:test:b"])), (unreached, Map.empty)]
                journaled :: Map (MutantId, Text) RunObservation
                journaled = Map.fromList [((killed, "pkg:test:a"), failedWithWitness), ((lacking, "pkg:test:b"), passedWithWitness)]
            decidedFrom (\mutant suite -> Map.lookup (mutant, suite) journaled) reach @?= Map.fromList [(killed, (Killed, Map.singleton "pkg:test:a" "pkg:test:a")), (unreached, (NotReached, Map.empty))]
        , testProperty "takes exactly the mutants whose runs in the model's order all have an observation as decided by the observations, each with the status of the whole phase and the runs that the model makes" (withTests 300 (property decidedByObservations))
        , testGroup
            "schedule"
            [ testCase "fills a freed slot with the next mutant at once" rollingRefill
            , testCase "takes a record instead of a run and starts no run after a kill" reuseAndKill
            , testCase "waits only for an earlier representative in the schedule" $ do
                first' <- mutantId 1
                second <- mutantId 2
                let runs representative = fst (scheduleOf 2 Set.empty Map.empty (Map.singleton second representative) (Map.singleton second (Set.singleton "pkg:test:a")))
                runs first' @?= [startOf second "pkg:test:a" Shared]
                runs second @?= [startOf second "pkg:test:a" Shared]
            , testCase "starts a duplicate's runs only after its representative's inconclusive decision, without stalling a later mutant" representativeWait
            , testCase "confirms a shared timeout alone before the mutant's next suite or journal record" timeoutConfirmation
            , testCase "starts a run of a suite that goes alone only without other runs in flight" aloneSuite
            , testCase "starts no run after a stop and still decides the completed runs" stoppedSchedule
            , testProperty "gives the serial statuses, runs, and confirmations in every completion order within the limit" (withTests 500 (property everyOrder))
            ]
        ]

-- | The phase of a reach whose value for each suite is the suite's id.
phaseOf :: Map MutantId (Set Text) -> MutantPhase Text
phaseOf = startMutantPhase . Map.map (Map.fromSet id)

passedWithWitness :: RunObservation
passedWithWitness = RunObservation Passed Witnessed

failedWithWitness :: RunObservation
failedWithWitness = RunObservation Failed Witnessed

-- | One step of a phase that isn't its end: a run that it asked for, or a mutant that it decided.
type PhaseStep :: Type
data PhaseStep = Ran (MutantId, Text) | Announced MutantId MutantStatus
    deriving stock (Eq, Show)

{- | The runs that a phase asks for and the mutants that it decides, in their order, and the statuses at its end, given an oracle of observations.
A phase that asks for more runs than the budget fails, and so does one that decides more than 100 mutants.
No input here holds that many, so a wrong phase can't loop.
-}
steps :: Int -> ((MutantId, Text) -> RunObservation) -> MutantPhase suite -> Either String ([PhaseStep], [(MutantId, MutantStatus)])
steps budget oracle = go budget 100
  where
    go :: Int -> Int -> MutantPhase value -> Either String ([PhaseStep], [(MutantId, MutantStatus)])
    go runs decisions step = case step of
        PhaseComplete statuses -> Right ([], Map.toList statuses)
        RunNext mutant suite _ continue
            | runs <= 0 -> Left "the phase asked for more runs than its budget"
            | otherwise -> first (Ran (mutant, suite) :) <$> go (runs - 1) decisions (continue (oracle (mutant, suite)))
        MutantDecided mutant status next
            | decisions <= 0 -> Left "the phase decided more mutants than its budget"
            | otherwise -> first (Announced mutant status :) <$> go runs (decisions - 1) next

-- | The runs that a phase asks for in their order, and the statuses at its end, given an oracle of observations.
drive :: Int -> ((MutantId, Text) -> RunObservation) -> MutantPhase suite -> Either String ([(MutantId, Text)], [(MutantId, MutantStatus)])
drive budget oracle = fmap (first (\made -> [run | Ran run <- made])) . steps budget oracle

-- | The mutant id of 16 digits that end in this number.
mutantId :: Int -> IO MutantId
mutantId number = either (\rejection -> assertFailure ("expected a mutant id, but got " <> show rejection)) pure (parseMutantId (digitsOf number))

digitsOf :: Int -> Text
digitsOf number = Text.justifyRight 16 '0' (Text.pack (show number))

-- | The runs of the model: each mutant in ascending order of the ids, each in its reaching suites in ascending order, until the classification decides it.
model :: Map MutantId (Set Text) -> ((MutantId, Text) -> RunObservation) -> [(MutantId, Text)]
model reach oracle = concat [runsOf mutant suites [] | (mutant, suites) <- Map.toAscList reach]
  where
    runsOf :: MutantId -> Set Text -> [(Text, RunObservation)] -> [(MutantId, Text)]
    runsOf mutant suites made = case classifyMutant (observed suites made) of
        Decided _ -> [(mutant, suite) | (suite, _) <- made]
        Undecided (next :| _) -> runsOf mutant suites (made <> [(next, oracle (mutant, next))])

-- | The reach with the observations made so far, and nothing for each suite without a run.
observed :: Set Text -> [(Text, RunObservation)] -> Map Text (Maybe RunObservation)
observed suites made = Map.union (Map.fromList [(suite, Just observation) | (suite, observation) <- made]) (Map.fromSet (const Nothing) suites)

-- | A generated reach and an observation for each of its pairs.
phase :: PropertyT IO ()
phase = do
    count <- forAll (Gen.int (Range.linear 0 5))
    mutants <- traverse (evalEither . parseMutantId . digitsOf) [1 .. count]
    reachMap <- forAll (Map.fromList <$> traverse (\mutant -> (mutant,) . Set.fromList <$> Gen.frequency [(1, pure []), (5, Gen.subsequence ["pkg:test:a", "pkg:test:b", "pkg:test:c", "pkg:test:d"])]) mutants)
    let reach :: [(MutantId, Set Text)]
        reach = Map.toList reachMap
    observations <- forAll (Map.fromList <$> traverse (\(mutant, suites) -> (mutant,) <$> traverse (const genObservation) (Map.fromSet id suites)) reach)
    let oracle :: (MutantId, Text) -> RunObservation
        oracle (mutant, suite) = fromMaybe passedWithWitness (Map.lookup mutant observations >>= Map.lookup suite)
        pairs :: Int
        pairs = sum [Set.size suites | (_, suites) <- reach]
        killedEarly :: Bool
        killedEarly = or [any (\suite -> oracle (mutant, suite) == failedWithWitness) (drop 1 (reverse (Set.toAscList suites))) | (mutant, suites) <- reach]
    cover 10 "a mutant is killed before its last suite" killedEarly
    cover 10 "a mutant has no reaching suite" (any (Set.null . snd) reach)
    cover 5 "a mutant survives in more than one suite" (any (\(mutant, suites) -> Set.size suites > 1 && all (\suite -> oracle (mutant, suite) == passedWithWitness) suites) reach)
    (runs, ended) <- either (\problem -> annotate problem >> failure) pure (drive pairs oracle (phaseOf reachMap))
    let statuses = Map.fromList ended
        runsOfMutant mutant = [suite | (other, suite) <- runs, other == mutant]
    Map.keysSet statuses === Set.fromList mutants
    assert (all (\(mutant, suite) -> maybe False (Set.member suite) (lookup mutant reach)) runs)
    runs === nub runs
    runs === model reachMap oracle
    sequence_
        [ do
            let made = [(suite, oracle (mutant, suite)) | suite <- runsOfMutant mutant]
                status = Map.lookup mutant statuses
            (status == Just Survived) === (not (Set.null suites) && Set.toList suites == map fst made && all ((== passedWithWitness) . snd) made)
            (status == Just Killed) === (fmap snd (listToMaybe (reverse made)) == Just failedWithWitness)
            [status | Set.null suites] === [Just NotReached | Set.null suites]
            fmap Decided status === Just (classifyMutant (observed suites made))
        | (mutant, suites) <- reach
        ]

genObservation :: Gen RunObservation
genObservation =
    Gen.frequency
        [ (4, pure passedWithWitness)
        , (3, pure failedWithWitness)
        , (1, Gen.element [RunObservation ending witness | ending <- [Passed, Failed, TimedOut, ExceededOutputLimit], witness <- [Witnessed, Unwitnessed]])
        ]

{- | A generated reach and an observation for each of its pairs, whose steps must hold each mutant's runs and then the mutant with its status at the end.
The mutants follow the ascending order of their ids, so each announcement comes after its mutant's last run and before the next mutant's first run.
-}
announcements :: PropertyT IO ()
announcements = do
    count <- forAll (Gen.int (Range.linear 0 5))
    mutants <- traverse (evalEither . parseMutantId . digitsOf) [1 .. count]
    reach <- forAll (Map.fromList <$> traverse (\mutant -> (mutant,) . Set.fromList <$> Gen.subsequence ["pkg:test:a", "pkg:test:b", "pkg:test:c"]) mutants)
    observations <- forAll (Map.fromList <$> traverse (\pair -> (pair,) <$> genObservation) [(mutant, suite) | (mutant, suites) <- Map.toList reach, suite <- Set.toList suites])
    let oracle :: (MutantId, Text) -> RunObservation
        oracle pair = Map.findWithDefault passedWithWitness pair observations
    cover 10 "a mutant has no reaching suite" (any Set.null reach)
    cover 10 "a mutant has more than one reaching suite" (any ((> 1) . Set.size) reach)
    (made, ended) <- either (\problem -> annotate problem >> failure) pure (steps (Map.size observations) oracle (phaseOf reach))
    map fst ended === Map.keys reach
    made === concat [[step | step@(Ran (other, _)) <- made, other == mutant] <> [Announced mutant status] | (mutant, status) <- ended]

{- | A generated reach and observations for some of its pairs.
A mutant belongs to the decided ones exactly when every run that the model makes for it has an observation.
The model asks for each pair that the observations before it leave undecided, so a missing pair that the phase would need always shows among the model's runs.
-}
decidedByObservations :: PropertyT IO ()
decidedByObservations = do
    count <- forAll (Gen.int (Range.linear 0 5))
    mutants <- traverse (evalEither . parseMutantId . digitsOf) [1 .. count]
    reach <- forAll (Map.fromList <$> traverse (\mutant -> (mutant,) . Set.fromList <$> Gen.subsequence ["pkg:test:a", "pkg:test:b", "pkg:test:c"]) mutants)
    observations <- forAll (Map.fromList . concat <$> traverse (\pair -> Gen.frequency [(1, pure []), (3, (\observation -> [(pair, observation)]) <$> genObservation)]) [(mutant, suite) | (mutant, suites) <- Map.toList reach, suite <- Set.toList suites])
    let oracle :: (MutantId, Text) -> RunObservation
        oracle pair = Map.findWithDefault passedWithWitness pair observations
        expected = Set.fromList [mutant | mutant <- Map.keys reach, all (`Map.member` observations) [run | run@(other, _) <- model reach oracle, other == mutant]]
    cover 10 "a mutant with a reaching suite is decided" (any (\(mutant, suites) -> not (Set.null suites) && Set.member mutant expected) (Map.toList reach))
    cover 10 "a mutant is undecided" (Set.size expected < Map.size reach)
    (_, ended) <- either (\problem -> annotate problem >> failure) pure (steps (length (model reach oracle)) oracle (phaseOf reach))
    decidedFrom (\mutant suite -> Map.lookup (mutant, suite) observations) (Map.map (Map.fromSet id) reach)
        === Map.fromList [(mutant, (status, Map.fromList [(suite, suite) | (other, suite) <- model reach oracle, other == mutant])) | (mutant, status) <- ended, Set.member mutant expected]

-- | A generated reach whose value for each pair is the pair itself, so a run that carries another pair's value shows.
values :: PropertyT IO ()
values = do
    count <- forAll (Gen.int (Range.linear 1 4))
    mutants <- traverse (evalEither . parseMutantId . digitsOf) [1 .. count]
    reach <- forAll (Map.fromList <$> traverse (\mutant -> (mutant,) . Set.fromList <$> Gen.subsequence ["pkg:test:a", "pkg:test:b", "pkg:test:c"]) mutants)
    observation <- forAll (Gen.element [passedWithWitness, RunObservation Passed Unwitnessed])
    cover 20 "a mutant runs in more than one suite" (any ((> 1) . Set.size) reach)
    let carried :: Int -> MutantPhase (MutantId, Text) -> [((MutantId, Text), (MutantId, Text))]
        carried budget step = case step of
            RunNext mutant suite value continue | budget > 0 -> ((mutant, suite), value) : carried (budget - 1) (continue observation)
            MutantDecided _ _ next | budget > 0 -> carried (budget - 1) next
            _ -> []
        requested = carried 20 (startMutantPhase (Map.mapWithKey (\mutant suites -> Map.fromSet (mutant,) suites) reach))
    assert (not (null requested) || all Set.null reach)
    [value | (_, value) <- requested] === [pair | (pair, _) <- requested]

-- | Schedule a reach where each suite carries its ID as its value.
scheduleOf :: Int -> Set Text -> Map (MutantId, Text) RunObservation -> Map MutantId MutantId -> Map MutantId (Set Text) -> ([Event Text], Schedule Text)
scheduleOf limit alone records representatives = startSchedule limit alone (\mutant suite -> Map.lookup (mutant, suite) records) representatives . Map.map (Map.fromSet id)

-- | The start of the run of this mutant in this suite, whose value is the suite's id.
startOf :: MutantId -> Text -> Attempt -> Event Text
startOf mutant suite = Started mutant suite suite

timedOut :: RunObservation
timedOut = RunObservation TimedOut Unwitnessed

rollingRefill :: Assertion
rollingRefill = do
    first' <- mutantId 1
    second <- mutantId 2
    third <- mutantId 3
    let (initial, schedule) = scheduleOf 2 Set.empty Map.empty Map.empty (Map.fromList [(mutant, Set.singleton "pkg:test:a") | mutant <- [first', second, third]])
    initial @?= [startOf first' "pkg:test:a" Shared, startOf second "pkg:test:a" Shared]
    fst (completeRun second passedWithWitness schedule) @?= [Concluded second Survived, startOf third "pkg:test:a" Shared]
    fst (completeRun third passedWithWitness schedule) @?= []

reuseAndKill :: Assertion
reuseAndKill = do
    reused <- mutantId 1
    killed <- mutantId 2
    let suites :: Set Text
        suites = Set.fromList ["pkg:test:a", "pkg:test:b"]
        (initial, schedule) = scheduleOf 2 Set.empty (Map.singleton (reused, "pkg:test:a") passedWithWitness) Map.empty (Map.fromList [(reused, suites), (killed, suites)])
    initial @?= [Reused reused "pkg:test:a", startOf reused "pkg:test:b" Shared, startOf killed "pkg:test:a" Shared]
    fst (completeRun killed failedWithWitness schedule) @?= [Concluded killed Killed]

representativeWait :: Assertion
representativeWait = do
    representative <- mutantId 1
    dependent <- mutantId 2
    later <- mutantId 3
    let reach :: Map MutantId (Set Text)
        reach = Map.fromList [(mutant, Set.singleton "pkg:test:a") | mutant <- [representative, dependent, later]]
        (initial, schedule) = scheduleOf 2 Set.empty Map.empty (Map.singleton dependent representative) reach
    initial @?= [startOf representative "pkg:test:a" Shared, startOf later "pkg:test:a" Shared]
    fst (completeRun representative (RunObservation Passed Unwitnessed) schedule) @?= [Concluded representative NotActivated, startOf dependent "pkg:test:a" Shared]
    fst (completeRun representative failedWithWitness schedule) @?= [Concluded representative Killed, Duplicated dependent representative]
    fst (completeRun later failedWithWitness schedule) @?= [Concluded later Killed]
    let (_, both) = scheduleOf 2 Set.empty Map.empty (Map.fromList [(dependent, representative), (later, representative)]) reach
    fst (completeRun representative passedWithWitness both) @?= [Concluded representative Survived, Duplicated dependent representative, Duplicated later representative]

{- | The confirmation waits for every other run in flight.
A detection during confirmation ends the chain.
-}
timeoutConfirmation :: Assertion
timeoutConfirmation = do
    slow <- mutantId 1
    other <- mutantId 2
    later <- mutantId 3
    let reach :: Map MutantId (Set Text)
        reach = Map.fromList [(slow, Set.fromList ["pkg:test:a", "pkg:test:b"]), (other, Set.singleton "pkg:test:a"), (later, Set.singleton "pkg:test:a")]
        (initial, schedule) = scheduleOf 3 Set.empty Map.empty Map.empty reach
        (afterTimeout, held) = completeRun slow timedOut schedule
        (afterOther, waiting) = completeRun other passedWithWitness held
        (afterLater, confirming) = completeRun later passedWithWitness waiting
        decide :: RunObservation -> RunObservation -> [Event Text]
        decide confirmation following =
            let (events, continued) = completeRun slow confirmation confirming
             in events <> fst (completeRun slow following continued)
    initial @?= [startOf slow "pkg:test:a" Shared, startOf other "pkg:test:a" Shared, startOf later "pkg:test:a" Shared]
    afterTimeout @?= []
    afterOther @?= [Concluded other Survived]
    afterLater @?= [Concluded later Survived, startOf slow "pkg:test:a" Confirming]
    decide timedOut failedWithWitness @?= [startOf slow "pkg:test:b" Shared, Concluded slow Killed]
    decide timedOut passedWithWitness @?= [startOf slow "pkg:test:b" Shared, Concluded slow Timeout]
    decide passedWithWitness passedWithWitness @?= [startOf slow "pkg:test:b" Shared, Concluded slow Survived]
    fst (completeRun slow failedWithWitness confirming) @?= [Concluded slow Killed]
    fst (completeRun later passedWithWitness (stopSchedule waiting)) @?= [Concluded later Survived]
    fst (completeRun slow timedOut (stopSchedule confirming)) @?= []
    let (_, journaled) = scheduleOf 3 Set.empty (Map.singleton (slow, "pkg:test:b") failedWithWitness) Map.empty reach
        (beforeConfirmation, recorded) = completeRun slow timedOut journaled
        (_, isolated) = completeRun later passedWithWitness (snd (completeRun other passedWithWitness recorded))
    beforeConfirmation @?= []
    fst (completeRun slow timedOut isolated) @?= [Reused slow "pkg:test:b", Concluded slow Killed]

aloneSuite :: Assertion
aloneSuite = do
    first' <- mutantId 1
    second <- mutantId 2
    let (initial, schedule) = scheduleOf 2 (Set.singleton "pkg:test:a") Map.empty Map.empty (Map.fromList [(first', Set.singleton "pkg:test:a"), (second, Set.singleton "pkg:test:b")])
    initial @?= [startOf first' "pkg:test:a" Alone]
    fst (completeRun first' passedWithWitness schedule) @?= [Concluded first' Survived, startOf second "pkg:test:b" Shared]

stoppedSchedule :: Assertion
stoppedSchedule = do
    first' <- mutantId 1
    second <- mutantId 2
    third <- mutantId 3
    let (_, schedule) = scheduleOf 2 Set.empty Map.empty Map.empty (Map.fromList [(mutant, Set.fromList ["pkg:test:a", "pkg:test:b"]) | mutant <- [first', second, third]])
        stopped = stopSchedule schedule
    fst (completeRun first' failedWithWitness stopped) @?= [Concluded first' Killed]
    fst (completeRun second passedWithWitness stopped) @?= []

-- | The mutant that an event decides, if it decides one.
decisionOf :: Event suite -> Maybe MutantId
decisionOf event = case event of
    Concluded mutant _ -> Just mutant
    Duplicated mutant _ -> Just mutant
    _ -> Nothing

-- | The suite of this mutant's start or record in an event, with the start's attempt.
stepOf :: MutantId -> Event suite -> [(Text, Maybe Attempt)]
stepOf mutant event = case event of
    Started other suite _ attempt | other == mutant -> [(suite, Just attempt)]
    Reused other suite | other == mutant -> [(suite, Nothing)]
    _ -> []

-- | A run in flight records its mutant, its suite, and how it shares the machine.
type Flight :: Type
type Flight = (MutantId, Text, Attempt)

{- | The events of a schedule in every order in which its runs in flight can complete, each run with the oracle's observation.
Reject concurrent runs of the same mutant, excess runs, and any overlap with an exclusive run.
Reject histories with more than 40 completions.
-}
completionOrders :: Int -> (Flight -> RunObservation) -> ([Event Text], Schedule Text) -> Either String [[Event Text]]
completionOrders limit oracle = uncurry (go (40 :: Int) [])
  where
    go :: Int -> [Flight] -> [Event Text] -> Schedule Text -> Either String [[Event Text]]
    go budget running events schedule = do
        flights <- foldM start running events
        case flights of
            [] -> Right [events]
            _
                | budget <= 0 -> Left "the schedule completed more runs than its budget"
                | otherwise -> map (events <>) . concat <$> traverse (\flight@(mutant, _, _) -> uncurry (go (budget - 1) (filter (/= flight) flights)) (completeRun mutant (oracle flight) schedule)) flights

    start :: [Flight] -> Event Text -> Either String [Flight]
    start running event = case event of
        Started mutant suite _ attempt
            | any (\(other, _, _) -> other == mutant) running -> Left "a mutant started a second run in flight"
            | length running >= limit -> Left "the schedule started more runs than its limit"
            | any (\(_, _, other) -> other /= Shared) running || (attempt /= Shared && not (null running)) -> Left "a run that goes alone overlapped another run"
            | otherwise -> Right (running <> [(mutant, suite, attempt)])
        _ -> Right running

{- | The statuses and runs of the serial campaign, where each mutant follows the ascending order of the ids.
A mutant is a duplicate when its representative came before it with a conclusive status, and otherwise its phase takes each record before a run.
-}
serialModel :: Map MutantId MutantId -> Map (MutantId, Text) RunObservation -> ((MutantId, Text) -> RunObservation) -> Map MutantId (Set Text) -> Either String (Map MutantId MutantStatus, [(MutantId, Text)])
serialModel representatives records oracle = foldM measure (Map.empty, []) . Map.toAscList
  where
    measure (statuses, runs) (mutant, suites) = case Map.lookup mutant representatives >>= (`Map.lookup` statuses) of
        Just status | status `elem` [Killed, Survived] -> Right (Map.insert mutant Duplicate statuses, runs)
        _ -> do
            (made, ended) <- drive 10 (\pair -> Map.findWithDefault (oracle pair) pair records) (phaseOf (Map.singleton mutant suites))
            pure (Map.union statuses (Map.fromList ended), runs <> filter (`Map.notMember` records) made)

{- | A generated reach of up to three mutants in two suites, with records, representatives of earlier mutants, timeouts, and suites that go alone.
Every completion order decides each mutant once with the serial status and preserves its suite order.
The schedule confirms exactly the shared timeouts, each right after its run and before the mutant's next start or record.
A dependent starts no run before its representative's decision, and no mutant starts a run after its decision.
-}
everyOrder :: PropertyT IO ()
everyOrder = do
    count <- forAll (Gen.int (Range.constant 1 3))
    mutants <- traverse (evalEither . parseMutantId . digitsOf) [1 .. count]
    reach <- forAll (Map.fromList <$> traverse (\mutant -> (mutant,) . Set.fromList <$> Gen.subsequence ["pkg:test:a", "pkg:test:b"]) mutants)
    let pairs = [(mutant, suite) | (mutant, suites) <- Map.toList reach, suite <- Set.toList suites]
    observations <- forAll (Map.fromList <$> traverse (\pair -> (pair,) <$> Gen.frequency [(3, genObservation), (1, Gen.element [timedOut, RunObservation TimedOut Witnessed])]) pairs)
    records <- forAll (Map.fromList . concat <$> traverse (\pair -> Gen.frequency [(4, pure []), (1, (\observation -> [(pair, observation)]) <$> genObservation)]) pairs)
    representatives <- forAll (Map.fromList . concat <$> traverse (\(index, mutant) -> Gen.frequency [(2, pure []), (1, (\representative -> [(mutant, representative)]) <$> Gen.element (take index mutants))]) (drop 1 (zip [0 ..] mutants)))
    alone <- forAll (Set.fromList <$> Gen.subsequence ["pkg:test:a", "pkg:test:b"])
    limit <- forAll (Gen.int (Range.constant 2 3))
    let observe :: (MutantId, Text) -> RunObservation
        observe pair = Map.findWithDefault passedWithWitness pair observations
    (statuses, runs) <- evalEither (serialModel representatives records observe reach)
    histories <- evalEither (completionOrders limit (\(mutant, suite, _) -> observe (mutant, suite)) (scheduleOf limit alone records representatives reach))
    let confirmations = sort [pair | pair@(_, suite) <- runs, Set.notMember suite alone, runEnding (observe pair) == TimedOut]
    cover 10 "runs of two mutants" (length (nub (map fst runs)) > 1)
    cover 5 "multiple completion orders" (length histories > 1)
    cover 5 "a duplicate" (Duplicate `elem` statuses)
    cover 5 "an inconclusive representative" (any (\representative -> Map.lookup representative statuses `notElem` [Just Killed, Just Survived]) representatives)
    cover 5 "a confirmation" (not (null confirmations))
    cover 5 "a run of a suite that goes alone" (any ((`Set.member` alone) . snd) runs)
    for_ histories $ \events -> do
        let decisions = [(mutant, status) | Concluded mutant status <- events] <> [(mutant, Duplicate) | Duplicated mutant _ <- events]
            starts = [(mutant, suite, attempt) | Started mutant suite _ attempt <- events]
            measuring = [(mutant, suite) | (mutant, suite, attempt) <- starts, attempt /= Confirming]
            decidedAt mutant = length (takeWhile (/= Just mutant) (map decisionOf events))
            startedAt mutant = [index | (index, Started other _ _ _) <- zip [0 :: Int ..] events, other == mutant]
        (length decisions, Map.fromList decisions) === (Map.size statuses, statuses)
        sort measuring === sort runs
        sort [(mutant, suite) | (mutant, suite, Confirming) <- starts] === confirmations
        [attempt == Alone | (_, _, attempt) <- starts, attempt /= Confirming] === [Set.member suite alone | (_, suite) <- measuring]
        for_ (Map.keys reach) $ \mutant -> do
            let made = [suite | (other, suite) <- measuring, other == mutant]
                trail = concatMap (stepOf mutant) events
                ordinary = [step | step@(_, attempt) <- trail, attempt /= Just Confirming]
            made === sort made
            trail === concat [step : [(suite, Just Confirming) | attempt == Just Shared, runEnding (observe (mutant, suite)) == TimedOut] | step@(suite, attempt) <- ordinary]
            map fst ordinary === Set.toAscList (Set.fromList (map fst ordinary))
            assert (all (< decidedAt mutant) (startedAt mutant))
        for_ (Map.toList representatives) $ \(dependent, representative) ->
            assert (all (> decidedAt representative) (startedAt dependent))
