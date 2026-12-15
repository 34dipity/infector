{-# LANGUAGE OverloadedStrings #-}

-- | The statuses of mutants, the classification of a mutant from its runs, and the summary of a campaign.
module ResultTests (resultTests) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Hedgehog (Gen, cover, forAll, property, success, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.Result (
    Classification (Decided, Undecided),
    MutantStatus (Ignored, Killed, NotActivated, NotReached, OutputLimit, Survived, Timeout),
    RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut),
    RunObservation (RunObservation),
    Witness (Unwitnessed, Witnessed),
    classifyMutant,
    renderMutantStatus,
    summarize,
    summaryCount,
    summaryScore,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

resultTests :: TestTree
resultTests =
    testGroup
        "result"
        [ testCase "renders each status as reports write it" $
            [(status, renderMutantStatus status) | status <- [Killed, Survived, NotReached, NotActivated, Timeout, OutputLimit, Ignored]]
                @?= [ (Killed, "killed")
                    , (Survived, "survived")
                    , (NotReached, "not-reached")
                    , (NotActivated, "not-activated")
                    , (Timeout, "timeout")
                    , (OutputLimit, "output-limit")
                    , (Ignored, "ignored")
                    ]
        , verdictTests
        , mutantResultTests
        , classificationProperties
        , testGroup
            "summary"
            [ testProperty "counts each status as often as the statuses hold it" $ property $ do
                statuses <- forAll (Gen.list (Range.linear 0 30) Gen.enumBounded)
                [(status, summaryCount status (summarize statuses)) | status <- allStatuses]
                    === [(status, length (filter (== status) statuses)) | status <- allStatuses]
            , testProperty "gives counters that add up to the number of statuses" $ property $ do
                statuses <- forAll (Gen.list (Range.linear 0 30) Gen.enumBounded)
                sum [summaryCount status (summarize statuses) | status <- allStatuses] === length statuses
            , testProperty "scores kills over killed, survived, and not-reached mutants alone" $ property $ do
                statuses <- forAll (Gen.list (Range.linear 0 30) Gen.enumBounded)
                summaryScore (summarize statuses) === (length (filter (== Killed) statuses), length (filter (`elem` [Killed, Survived, NotReached]) statuses))
            , testCase "leaves duplicates, equivalent, ignored, inconclusive, and pending mutants out of the score" $
                summaryScore (summarize ([minBound .. maxBound] <> [Killed, Survived])) @?= (2, 5)
            ]
        ]
  where
    allStatuses :: [MutantStatus]
    allStatuses = [minBound .. maxBound]

{- | Properties of the classification over generated runs of up to four suites.
The generator gives a third of the maps one run for every suite, and a run passed with a witness in one case of six.
Maps where every suite survived thus occur often.
-}
classificationProperties :: TestTree
classificationProperties =
    testGroup
        "classification properties"
        [ testProperty "classifies a mutant as killed exactly when a suite failed with a witness" $ property $ do
            observations <- forAll genObservations
            cover 5 "a suite failed with a witness" (anyKilling observations)
            (classifyMutant observations == Decided Killed) === anyKilling observations
        , testProperty "classifies a mutant as survived exactly when a suite reached it and every suite passed with a witness" $ property $ do
            observations <- forAll genObservations
            let surviving = not (null observations) && all (isRun Passed Witnessed) observations
            cover 3 "every suite passed with a witness" surviving
            (classifyMutant observations == Decided Survived) === surviving
        , testProperty "leaves a mutant undecided exactly when no suite killed it and a suite has no run, with exactly the suites without a run" $ property $ do
            observations <- forAll genObservations
            let missing = [suite | (suite, Nothing) <- Map.toList observations]
            cover 10 "undecided" (not (anyKilling observations) && not (null missing))
            undecidedSuites (classifyMutant observations) === if anyKilling observations || null missing then Nothing else Just missing
        , testProperty "never changes a decided result when a suite without a run gets one" $ property $ do
            observations <- forAll genObservations
            suite <- forAll genSuite
            run <- forAll genObservation
            let withoutRun = Map.insert suite Nothing observations
            cover 5 "a suite killed the mutant while another suite has no run" (anyKilling withoutRun)
            case classifyMutant withoutRun of
                Decided status -> classifyMutant (Map.insert suite (Just run) withoutRun) === Decided status
                Undecided _ -> success
        , testProperty "classifies a mutant as not-reached exactly when no suite reached it, and never as ignored" $ property $ do
            observations <- forAll genObservations
            let result = classifyMutant observations
            cover 2 "no reaching suite" (null observations)
            (result == Decided NotReached, result == Decided Ignored) === (null observations, False)
        ]
  where
    anyKilling :: Map Text (Maybe RunObservation) -> Bool
    anyKilling = any (isRun Failed Witnessed)

    -- Whether a suite has a run with this ending and this witness.
    isRun :: RunEnding -> Witness -> Maybe RunObservation -> Bool
    isRun ending witness run = case run of
        Just (RunObservation observedEnding observedWitness) -> observedEnding == ending && observedWitness == witness
        Nothing -> False

    undecidedSuites :: Classification Text -> Maybe [Text]
    undecidedSuites classification = case classification of
        Undecided suites -> Just (toList suites)
        Decided _ -> Nothing

-- | The runs of a subset of four suites, either each suite's own run or one run for every suite.
genObservations :: Gen (Map Text (Maybe RunObservation))
genObservations = do
    suites <- Gen.subsequence ["a", "b", "c", "d"]
    Gen.frequency
        [ (2, Map.fromList <$> traverse (\suite -> (,) suite <$> genRun) suites)
        , (1, (\run -> Map.fromList [(suite, run) | suite <- suites]) <$> genRun)
        ]

-- | A missing run in one case of six, a run passed with a witness in one case of six, and any of the eight cells otherwise.
genRun :: Gen (Maybe RunObservation)
genRun = Gen.frequency [(1, pure Nothing), (1, pure (Just (RunObservation Passed Witnessed))), (4, Just <$> genObservation)]

genObservation :: Gen RunObservation
genObservation = RunObservation <$> Gen.enumBounded <*> Gen.enumBounded

genSuite :: Gen Text
genSuite = Gen.element ["a", "b", "c", "d", "e"]

{- | The result of a mutant over the suites that reached it.
Each pair of the precedence puts the stronger verdict once on the first suite and once on the second, so the place of a suite never decides.
-}
mutantResultTests :: TestTree
mutantResultTests =
    testGroup
        "result of a mutant"
        [ testCase "classifies a mutant without a reaching suite as not-reached" $
            classifyMutant (Map.empty :: Map Text (Maybe RunObservation)) @?= Decided NotReached
        , testCase "classifies a mutant as killed when one suite killed it, while the other suite has no run" $
            [classifyAll [("a", killing), ("b", Nothing)], classifyAll [("a", Nothing), ("b", killing)]]
                @?= [Decided Killed, Decided Killed]
        , testCase "leaves a mutant undecided with exactly the suites without a run, in ascending order" $
            classifyAll [("c", surviving), ("b", Nothing), ("a", Nothing)] @?= Undecided ("a" :| ["b"])
        , testCase "leaves a mutant undecided when a suite timed out and another suite has no run" $
            [classifyAll [("a", timingOut), ("b", Nothing)], classifyAll [("a", Nothing), ("b", timingOut)]]
                @?= [Undecided ("b" :| []), Undecided ("a" :| [])]
        , testCase "leaves a mutant undecided when a failed run without a witness sits beside a suite without a run" $
            classifyAll [("a", unactivated Failed), ("b", Nothing)] @?= Undecided ("b" :| [])
        , testCase "leaves a mutant undecided when no suite has a run" $
            classifyAll [("b", Nothing), ("a", Nothing)] @?= Undecided ("a" :| ["b"])
        , testCase "classifies a mutant as survived when every suite passed with a witness" $
            classifyAll [("a", surviving), ("b", surviving)] @?= Decided Survived
        , precedes "killed" killing "timeout" timingOut Killed
        , precedes "killed" killing "output-limit" exceeding Killed
        , precedes "killed" killing "not-activated" (unactivated Passed) Killed
        , precedes "killed" killing "survived" surviving Killed
        , precedes "timeout" timingOut "output-limit" exceeding Timeout
        , precedes "timeout" timingOut "not-activated" (unactivated Passed) Timeout
        , precedes "timeout" timingOut "survived" surviving Timeout
        , precedes "output-limit" exceeding "not-activated" (unactivated Failed) OutputLimit
        , precedes "output-limit" exceeding "survived" surviving OutputLimit
        , precedes "not-activated" (unactivated Passed) "survived" surviving NotActivated
        ]
  where
    -- The result of two suites whose verdicts are this pair, with the stronger verdict on either suite.
    precedes :: String -> Maybe RunObservation -> String -> Maybe RunObservation -> MutantStatus -> TestTree
    precedes stronger strongerRun weaker weakerRun status =
        testCase ("lets " <> stronger <> " win over " <> weaker) $
            [classifyAll [("a", strongerRun), ("b", weakerRun)], classifyAll [("a", weakerRun), ("b", strongerRun)]]
                @?= [Decided status, Decided status]

    classifyAll :: [(Text, Maybe RunObservation)] -> Classification Text
    classifyAll = classifyMutant . Map.fromList

    killing :: Maybe RunObservation
    killing = Just (RunObservation Failed Witnessed)

    timingOut :: Maybe RunObservation
    timingOut = Just (RunObservation TimedOut Witnessed)

    exceeding :: Maybe RunObservation
    exceeding = Just (RunObservation ExceededOutputLimit Unwitnessed)

    unactivated :: RunEnding -> Maybe RunObservation
    unactivated ending = Just (RunObservation ending Unwitnessed)

    surviving :: Maybe RunObservation
    surviving = Just (RunObservation Passed Witnessed)

-- | The verdict of one run, as the result of a mutant that one suite reached and ran.
verdictTests :: TestTree
verdictTests =
    testGroup
        "verdict of one run"
        [ cell "a failed run with a witness as killed" Failed Witnessed Killed
        , cell "a run that timed out with a witness as timeout" TimedOut Witnessed Timeout
        , cell "a run that timed out without a witness as timeout" TimedOut Unwitnessed Timeout
        , cell "a run that exceeded the output limit with a witness as output-limit" ExceededOutputLimit Witnessed OutputLimit
        , cell "a run that exceeded the output limit without a witness as output-limit" ExceededOutputLimit Unwitnessed OutputLimit
        , cell "a passed run without a witness as not-activated" Passed Unwitnessed NotActivated
        , cell "a failed run without a witness as not-activated" Failed Unwitnessed NotActivated
        , cell "a passed run with a witness as survived" Passed Witnessed Survived
        ]
  where
    cell :: String -> RunEnding -> Witness -> MutantStatus -> TestTree
    cell description ending witness status =
        testCase ("classifies " <> description) $
            classifyMutant (Map.singleton ("layout-test" :: Text) (Just (RunObservation ending witness))) @?= Decided status
