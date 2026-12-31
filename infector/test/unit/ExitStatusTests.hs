{-# LANGUAGE OverloadedStrings #-}

-- | The exit statuses of @infector@, how the process ends with one, what a repeated signal means, and the status of a completed campaign.
module ExitStatusTests (exitStatusTests) where

import Data.List (mapAccumL)
import Data.Ratio ((%))
import Hedgehog (assert, cover, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CommandLine (parseMinimumScore)
import Infector.Core.ExitStatus (
    ExitStatus (BaselineFailed, BuildFailed, GatePassed, InconclusiveResults, InfrastructureError, Interrupted, UndetectedMutants, UsageError),
    ProcessEnd (EndBySignal, ExitWithStatus),
    ProcessPlace (AnyOtherProcess, FirstProcess),
    ScoreComparison (FallsBelowMinimum, MeetsMinimum, NoScoreData),
    compareScore,
    completedExitStatus,
    exitStatusCode,
    processEnd,
    processPlace,
    scoredExitStatus,
 )
import Infector.Core.Interruption (Delivery (FirstSignal, SameInterruption, SecondSignal), InterruptingSignal (Hangup, Interrupt, Quit, Terminate), MonotonicTime (MonotonicTime), RecordedSignal (RecordedSignal), recordDelivery)
import Infector.Core.Result (MutantStatus (Duplicate, Equivalent, Ignored, Killed, NotActivated, NotReached, OutputLimit, Survived, Timeout), summarize)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

exitStatusTests :: TestTree
exitStatusTests =
    testGroup
        "exit status"
        [ testCase "gives each status its code, and an interruption 128 plus its signal's number" $
            [(status, exitStatusCode status) | status <- [GatePassed, UndetectedMutants, InconclusiveResults, BaselineFailed, BuildFailed, InfrastructureError, UsageError] <> map Interrupted [minBound .. maxBound]]
                @?= [ (GatePassed, 0)
                    , (UndetectedMutants, 1)
                    , (InconclusiveResults, 2)
                    , (BaselineFailed, 3)
                    , (BuildFailed, 4)
                    , (InfrastructureError, 5)
                    , (UsageError, 64)
                    , (Interrupted Hangup, 129)
                    , (Interrupted Interrupt, 130)
                    , (Interrupted Quit, 131)
                    , (Interrupted Terminate, 143)
                    ]
        , processEndTests
        , completedTests
        , minimumScoreTests
        ]

-- | How the process ends, from its place, the recorded signal, and the status.
processEndTests :: TestTree
processEndTests =
    testGroup
        "process end"
        [ testCase "takes process 1 by its id alone" $
            map processPlace [1, 0, 2, 4194304] @?= [FirstProcess, AnyOtherProcess, AnyOtherProcess, AnyOtherProcess]
        , testCase "exits with the status when no signal came, in either place" $
            [processEnd place Nothing status | place <- [AnyOtherProcess, FirstProcess], status <- [GatePassed, UndetectedMutants, InfrastructureError]]
                @?= map ExitWithStatus [0, 1, 5, 0, 1, 5]
        , testCase "ends an interrupted campaign by its own signal, whatever the record holds" $
            [processEnd AnyOtherProcess recorded (Interrupted Interrupt) | recorded <- [Nothing, Just Interrupt, Just Terminate]]
                @?= replicate 3 (EndBySignal Interrupt)
        , testCase "ends by the recorded signal after a campaign whose own status names none" $
            [processEnd AnyOtherProcess (Just Quit) status | status <- [GatePassed, UndetectedMutants, InfrastructureError]]
                @?= replicate 3 (EndBySignal Quit)
        , testCase "exits as process 1 with 128 plus the number of the signal that ends any other process" $
            [processEnd FirstProcess recorded status | (recorded, status) <- [(Nothing, Interrupted Hangup), (Just Quit, GatePassed), (Just Terminate, Interrupted Interrupt)]]
                @?= map ExitWithStatus [129, 131, 130]
        , testCase "takes a signal less than a second after the first as the same interruption and a later one as the second signal, and keeps the record of the first signal" $
            mapAccumL (\recorded (reading, signal) -> recordDelivery (MonotonicTime reading) signal recorded) Nothing [(5000000000, Terminate), (5999999999, Interrupt), (4000000000, Hangup), (6000000000, Quit)]
                @?= (Just (RecordedSignal Terminate (MonotonicTime 5000000000)), [FirstSignal, SameInterruption, SameInterruption, SecondSignal])
        ]

-- | The status of a completed campaign, from the statuses of its mutants.
completedTests :: TestTree
completedTests =
    testGroup
        "completed campaign"
        [ completes "a campaign without mutants as passed" [] GatePassed
        , completes "a campaign of killed and ignored mutants alone as passed" [Killed, Ignored, Killed] GatePassed
        , completes "a campaign with every mutant certified" [Equivalent] GatePassed
        , completes "a campaign with a survived mutant as undetected" [Killed, Survived] UndetectedMutants
        , completes "a campaign with a not-reached mutant as undetected" [NotReached, Ignored] UndetectedMutants
        , completes "a campaign with a survived mutant beside a timeout as undetected" [Timeout, Survived, Killed] UndetectedMutants
        , completes "a campaign with a not-reached mutant beside a not-activated mutant as undetected" [NotActivated, NotReached] UndetectedMutants
        , completes "a campaign with a not-activated mutant as inconclusive" [Killed, NotActivated] InconclusiveResults
        , completes "a campaign with a timeout as inconclusive" [Timeout, Ignored] InconclusiveResults
        , completes "a campaign with an output-limit result as inconclusive" [OutputLimit] InconclusiveResults
        , testProperty "gives one of the three statuses of a completed campaign by the rule for every campaign" $ property $ do
            statuses <- forAll (Gen.list (Range.linear 0 12) Gen.enumBounded)
            completedExitStatus (summarize statuses) === expected statuses
        ]
  where
    completes :: String -> [MutantStatus] -> ExitStatus -> TestTree
    completes description statuses status = testCase ("completes " <> description) (completedExitStatus (summarize statuses) @?= status)

-- | The rule, written over the statuses themselves.
expected :: [MutantStatus] -> ExitStatus
expected statuses
    | any (`elem` [Survived, NotReached]) statuses = UndetectedMutants
    | any (`elem` [NotActivated, Timeout, OutputLimit]) statuses = InconclusiveResults
    | otherwise = GatePassed

-- | Check the outcome at an inclusive score threshold.
minimumScoreTests :: TestTree
minimumScoreTests =
    testGroup
        "minimum score"
        [ testCase "passes at 65.625% with 21 kills out of 32 and fails at a slightly higher threshold" $ do
            let statuses = replicate 21 Killed <> replicate 6 Survived <> replicate 5 NotReached <> replicate 12 Equivalent <> replicate 10 Duplicate
            length statuses @?= 54
            gates "65.625" statuses MeetsMinimum GatePassed
            gates "65.62500000000001" statuses FallsBelowMinimum UndetectedMutants
            gates "65.624999999999999999999" statuses MeetsMinimum GatePassed
            gates "65.625" (NotActivated : statuses) MeetsMinimum InconclusiveResults
        , testCase "distinguishes decimal thresholds on either side of one third and two thirds" $ do
            gates "33.33333333333333333333" [Killed, Survived, NotReached] MeetsMinimum GatePassed
            gates "33.33333333333333333334" [Killed, Survived, NotReached] FallsBelowMinimum UndetectedMutants
            gates "66.66666666666666666666" [Killed, Killed, Survived] MeetsMinimum GatePassed
            gates "66.66666666666666666667" [Killed, Killed, Survived] FallsBelowMinimum UndetectedMutants
        , testCase "includes both endpoints" $ do
            gates "0" [Survived, NotReached] MeetsMinimum GatePassed
            gates "0.000" [Survived, Timeout] MeetsMinimum InconclusiveResults
            gates "100" [Killed, Killed, Ignored, Equivalent, Duplicate] MeetsMinimum GatePassed
            gates "100.0" [Killed, Survived] FallsBelowMinimum UndetectedMutants
        , testCase "lets inconclusive results decide the status only if the score passes" $ do
            gates "50" [Killed, Survived, Timeout, OutputLimit] MeetsMinimum InconclusiveResults
            gates "50.1" [Killed, Survived, Timeout, OutputLimit] FallsBelowMinimum UndetectedMutants
        , testCase "has no data without a counted mutant and keeps the status of the results" $ do
            gates "50" [] NoScoreData GatePassed
            gates "0" [Ignored, Equivalent, Duplicate] NoScoreData GatePassed
            gates "100" [Timeout, Ignored] NoScoreData InconclusiveResults
        , testProperty "compares the exact score with the minimum as rational numbers" $ property $ do
            statuses <- forAll (Gen.list (Range.linear 0 40) Gen.enumBounded)
            whole <- forAll (Gen.integral (Range.linear 0 100))
            fraction <- forAll (Gen.string (Range.linear 0 24) Gen.digit)
            let value = show whole <> (if null fraction then "" else '.' : fraction)
                percent = whole % 1 + foldl' (\total digit -> 10 * total + toInteger (fromEnum digit - fromEnum '0')) 0 fraction % 10 ^ length fraction
                kills = toInteger (length (filter (== Killed) statuses))
                counted = toInteger (length (filter (`elem` [Killed, Survived, NotReached]) statuses))
                summary = summarize statuses
                comparison
                    | counted == 0 = NoScoreData
                    | 100 * kills % counted >= percent = MeetsMinimum
                    | otherwise = FallsBelowMinimum
                status = case comparison of
                    NoScoreData -> expected statuses
                    FallsBelowMinimum -> UndetectedMutants
                    MeetsMinimum
                        | any (`elem` [NotActivated, Timeout, OutputLimit]) statuses -> InconclusiveResults
                        | otherwise -> GatePassed
            cover 5 "meets" (comparison == MeetsMinimum)
            cover 5 "falls below" (comparison == FallsBelowMinimum)
            case parseMinimumScore value of
                Nothing -> assert (percent > 100)
                Just threshold -> (compareScore threshold summary, scoredExitStatus threshold summary) === (comparison, status)
        ]
  where
    gates :: String -> [MutantStatus] -> ScoreComparison -> ExitStatus -> Assertion
    gates value statuses comparison status = case parseMinimumScore value of
        Just threshold -> (compareScore threshold (summarize statuses), scoredExitStatus threshold (summarize statuses)) @?= (comparison, status)
        Nothing -> assertFailure ("expected a minimum for " <> value)
