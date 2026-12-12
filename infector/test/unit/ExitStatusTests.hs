-- | The exit statuses of @infector@ and the status of a completed campaign.
module ExitStatusTests (exitStatusTests) where

import Hedgehog (forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.ExitStatus (
    ExitStatus (BaselineFailed, BuildFailed, GatePassed, InconclusiveResults, InfrastructureError, Interrupted, UndetectedMutants, UsageError),
    completedExitStatus,
    exitStatusCode,
 )
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Terminate))
import Infector.Core.Result (MutantStatus (Equivalent, Ignored, Killed, NotActivated, NotReached, OutputLimit, Survived, Timeout), summarize)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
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
                    , (Interrupted Terminate, 143)
                    ]
        , completedTests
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

    -- The rule, written over the statuses themselves.
    expected :: [MutantStatus] -> ExitStatus
    expected statuses
        | any (`elem` [Survived, NotReached]) statuses = UndetectedMutants
        | any (`elem` [NotActivated, Timeout, OutputLimit]) statuses = InconclusiveResults
        | otherwise = GatePassed
