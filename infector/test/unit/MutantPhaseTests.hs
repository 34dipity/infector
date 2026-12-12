{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The mutant phase as a state machine, driven by an oracle of observations with a bound on its runs.
The properties compare the phase with the reach and with the model of its order, so a phase that ends at once can't pass them.
-}
module MutantPhaseTests (mutantPhaseTests) where

import Data.Bifunctor (first)
import Data.Kind (Type)
import Data.List (nub)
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
import Infector.Core.Result (
    Classification (Decided, Undecided),
    MutantStatus (Killed, NotReached, Survived),
    RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut),
    RunObservation (RunObservation),
    Witness (Unwitnessed, Witnessed),
    classifyMutant,
 )
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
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
