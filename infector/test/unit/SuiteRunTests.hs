{-# LANGUAGE OverloadedStrings #-}

{- | The runs of a suite that a campaign starts, and what a finished run of a mutant shows.
Every environment here is synthetic, and no test reads the environment of the process.
-}
module SuiteRunTests (suiteRunTests) where

import Data.List (isPrefixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Typeable (typeOf)
import Hedgehog (Gen, PropertyT, cover, evalEither, forAll, property, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.CampaignFailure (CampaignFailure (ForeignTracedName))
import Infector.Core.CommandLine (DeadlinePolicy, deadlineFactor, deadlineFloor, defaultDeadlinePolicy, parseTimeoutFactor, parseTimeoutFloor)
import Infector.Core.Duration (Microseconds)
import Infector.Core.EnvironmentChange (VariableChange (SetTo))
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Quit, Terminate))
import Infector.Core.Result (RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut), RunObservation (RunObservation), Witness (Unwitnessed, Witnessed))
import Infector.Core.SuiteRun (
    DeadlineRunEnding (RunEndedAs, RunEndedBySignal),
    ProcessEnding (ExitedWith, KilledBy),
    SuiteRun (runArguments, runEnvironment, runExecutable, runTraceDirectory, runWorkingDirectory),
    SuiteSetup (SuiteSetup, setupArguments, setupChanges, setupEnvironment, setupExecutable, setupWorkingDirectory),
    baselineRun,
    deadlineRunEnding,
    deadlineUnder,
    mutantRun,
    observeMutantRun,
    outputLimitBytes,
    polledEnding,
    runEndingOf,
 )
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId, renderMutantId)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

suiteRunTests :: TestTree
suiteRunTests =
    testGroup
        "suite runs"
        [ testCase "names the interrupting signal that ended a run with a deadline, and fails the run as any signal does" $
            [(ending, runEndingOf ending) | ending <- map deadlineRunEnding [ExitedWith 0, ExitedWith 2, KilledBy 1, KilledBy 2, KilledBy 3, KilledBy 6, KilledBy 9, KilledBy 15]]
                @?= [ (RunEndedAs Passed, Passed)
                    , (RunEndedAs Failed, Failed)
                    , (RunEndedBySignal Hangup, Failed)
                    , (RunEndedBySignal Interrupt, Failed)
                    , (RunEndedBySignal Quit, Failed)
                    , (RunEndedAs Failed, Failed)
                    , (RunEndedAs Failed, Failed)
                    , (RunEndedBySignal Terminate, Failed)
                    ]
        , testCase "runs the baseline with the suite's command, private trace, temporary, and coverage paths" $
            runView (baselineRun (setupWith staleEnvironment) "/work/run/baseline/1")
                @?= ( "/work/layout/layout-test"
                    , ["--hide-successes"]
                    , "/work/layout"
                    , [("HOME", "/work/home"), ("HPCTIXFILE", "/work/run/baseline/1.tix"), ("INFECTOR_TRACE", "/work/run/baseline/1"), ("PATH", "/work/bin"), ("TMPDIR", "/work/run/baseline/1.tmp"), ("XINFECTOR_RUN", "1"), ("infector_trace", "2")]
                    , "/work/run/baseline/1"
                    )
        , testCase "runs a mutant with the baseline's environment plus INFECTOR_ACTIVE with its id" $ do
            mutant <- mutantIdOfDigits "0123456789abcdef"
            runView (mutantRun (setupWith staleEnvironment) "/work/run/mutants/0123456789abcdef/1/trace" mutant)
                @?= ( "/work/layout/layout-test"
                    , ["--hide-successes"]
                    , "/work/layout"
                    , [("HOME", "/work/home"), ("HPCTIXFILE", "/work/run/mutants/0123456789abcdef/1/trace.tix"), ("INFECTOR_ACTIVE", "0123456789abcdef"), ("INFECTOR_TRACE", "/work/run/mutants/0123456789abcdef/1/trace"), ("PATH", "/work/bin"), ("TMPDIR", "/work/run/mutants/0123456789abcdef/1/trace.tmp"), ("XINFECTOR_RUN", "1"), ("infector_trace", "2")]
                    , "/work/run/mutants/0123456789abcdef/1/trace"
                    )
        , testProperty "preserves inherited variables outside the names reserved for the run" $ property $ do
            environment <- forAll genEnvironment
            trace <- forAll (Gen.element ["/work/trace", "/work/run/trace dir", "/work/ünïcode"])
            mutant <- genMutantId
            cover 10 "the suite's environment holds a stale name of infector" (any (isPrefixOf "INFECTOR_") (Map.keys environment))
            cover 10 "the suite's environment holds a name that only resembles the prefix" (any (\name -> not ("INFECTOR_" `isPrefixOf` name) && "INFECTOR" `isPrefixOf` drop 1 name) (Map.keys environment))
            let kept = Map.filterWithKey (\name _ -> not ("INFECTOR_" `isPrefixOf` name)) environment
                expected = Map.union (Map.fromList [("INFECTOR_TRACE", trace), ("TMPDIR", trace <> ".tmp"), ("HPCTIXFILE", trace <> ".tix")]) kept
                setup = setupWith environment
            Map.toList (runEnvironment (baselineRun setup trace)) === Map.toList expected
            Map.toList (runEnvironment (mutantRun setup trace mutant)) === Map.toList (Map.insert "INFECTOR_ACTIVE" (Text.unpack (renderMutantId mutant)) expected)
        , testCase "bounds a mutant by the larger of a policy's floor and its factor times the slower baseline, rounded up and capped" $ do
            let policy :: String -> String -> Maybe DeadlinePolicy
                policy factor floorSeconds = parseTimeoutFactor factor defaultDeadlinePolicy >>= parseTimeoutFloor floorSeconds
                deadlines :: Maybe DeadlinePolicy -> Maybe [Microseconds]
                deadlines = fmap (\chosen -> map (deadlineUnder chosen) [0, 1666666666, 1666666667, 2000000000, 10 ^ (30 :: Int)])
            deadlines (Just defaultDeadlinePolicy) @?= Just [5000000, 5000000, 5000001, 6000000, maxBound]
            deadlines (policy "1" "0") @?= Just [0, 1666667, 1666667, 2000000, maxBound]
            deadlines (policy "1.0000001" "0.000001") @?= Just [1, 1666667, 1666667, 2000001, maxBound]
            deadlines (policy "99999999999999999999" "0") @?= Just [0, maxBound, maxBound, maxBound, maxBound]
            deadlines (policy "1" "9223372036854.775806") @?= Just [maxBound - 1, maxBound - 1, maxBound - 1, maxBound - 1, maxBound]
            deadlines (policy "1" "99999999999999999999") @?= Just (replicate 5 maxBound)
        , testCase "keeps a deadline and a time on the clock in the types of their units" $
            (show (typeOf deadlineUnder), show (typeOf polledEnding))
                @?= ("DeadlinePolicy -> Nanoseconds -> Microseconds", "Microseconds -> Nanoseconds -> Integer -> Maybe RunEnding")
        , testCase "reads the default's factor and floor from the values 3 and 5 in each spelling" $ do
            let bounds :: DeadlinePolicy -> (Rational, Integer)
                bounds chosen = (deadlineFactor chosen, deadlineFloor chosen)
                spelled :: [Maybe DeadlinePolicy]
                spelled = [parseTimeoutFactor factor defaultDeadlinePolicy >>= parseTimeoutFloor floorSeconds | (factor, floorSeconds) <- [("3", "5"), ("003.0", "5.000000")]]
            bounds defaultDeadlinePolicy @?= (3, 5000000)
            map (fmap bounds) spelled @?= replicate 2 (Just (3, 5000000))
        , testCase "ends a polled run at its deadline or beyond the output cap, and at its deadline when both hold" $ do
            outputLimitBytes @?= 64 * 1048576
            [polledEnding 5000000 elapsed captured | elapsed <- [4999999999, 5000000000], captured <- [0, outputLimitBytes, outputLimitBytes + 1]]
                @?= [Nothing, Nothing, Just ExceededOutputLimit, Just TimedOut, Just TimedOut, Just TimedOut]
        , testCase "observes a run of a mutant by its process's ending and its trace's names" $ do
            mutant <- mutantIdOfDigits "0123456789abcdef"
            [observeMutantRun mutant "layout:test:layout-test" ending names | (ending, names, _) <- observations] @?= [Right expected | (_, _, expected) <- observations]
        , testCase "fails a run of a mutant whose trace holds another name, alone or beside the mutant's id" $ do
            mutant <- mutantIdOfDigits "0123456789abcdef"
            [observeMutantRun mutant "layout:test:layout-test" ending names | (ending, names, _) <- strangers] @?= [Left (ForeignTracedName mutant "layout:test:layout-test" name) | (_, _, name) <- strangers]
        ]
  where
    observations :: [(ProcessEnding, [FilePath], RunObservation)]
    observations =
        [ (ExitedWith 0, ["0123456789abcdef"], RunObservation Passed Witnessed)
        , (ExitedWith 0, [], RunObservation Passed Unwitnessed)
        , (ExitedWith 1, ["0123456789abcdef"], RunObservation Failed Witnessed)
        , (ExitedWith 1, [], RunObservation Failed Unwitnessed)
        , (KilledBy 9, ["0123456789abcdef"], RunObservation Failed Witnessed)
        , (KilledBy 15, [], RunObservation Failed Unwitnessed)
        ]

    strangers :: [(ProcessEnding, [FilePath], FilePath)]
    strangers =
        [ (ExitedWith 0, ["fedcba9876543210"], "fedcba9876543210")
        , (ExitedWith 1, ["fedcba9876543210", "0123456789abcdef"], "fedcba9876543210")
        , (KilledBy 15, ["0123456789ABCDEF"], "0123456789ABCDEF")
        , (ExitedWith 0, ["core"], "core")
        , (ExitedWith 0, ["zz", "0123456789abcdef", "aa"], "aa")
        , (ExitedWith 1, ["fedcba9876543210"], "fedcba9876543210")
        , (KilledBy 9, ["core"], "core")
        ]

-- | An environment with stale names of infector beside names that only resemble the prefix.
staleEnvironment :: Map String String
staleEnvironment =
    Map.fromList
        [ ("PATH", "/work/bin")
        , ("HOME", "/work/home")
        , ("INFECTOR_TRACE", "/work/stale-trace")
        , ("TMPDIR", "/work/shared-tmp")
        , ("HPCTIXFILE", "/work/shared.tix")
        , ("INFECTOR_ACTIVE", "fedcba9876543210")
        , ("INFECTOR_CAPTURE_DIR", "/work/captures")
        , ("XINFECTOR_RUN", "1")
        , ("infector_trace", "2")
        ]

-- | The example suite with this environment.
setupWith :: Map String String -> SuiteSetup
setupWith environment =
    SuiteSetup
        { setupExecutable = "/work/layout/layout-test"
        , setupArguments = ["--hide-successes"]
        , setupWorkingDirectory = "/work/layout"
        , setupEnvironment = environment
        , setupChanges = Map.singleton "HASKELL_DIST_DIR" (SetTo "/work/layout/dist")
        }

-- | The parts of a run, since a run has no 'Show' instance.
runView :: SuiteRun -> (FilePath, [String], FilePath, [(String, String)], FilePath)
runView run = (runExecutable run, runArguments run, runWorkingDirectory run, Map.toList (runEnvironment run), runTraceDirectory run)

-- | A nonempty environment that often holds stale names of infector and names that only resemble the prefix.
genEnvironment :: Gen (Map String String)
genEnvironment = Gen.map (Range.linear 1 8) ((,) <$> genName <*> Gen.string (Range.linear 0 6) Gen.unicode)
  where
    genName :: Gen String
    genName =
        Gen.frequency
            [ (3, Gen.element ["PATH", "HOME", "LANG", "XDG_DATA_DIRS", "TMPDIR", "HPCTIXFILE"])
            , (2, Gen.element ["INFECTOR_TRACE", "INFECTOR_ACTIVE", "INFECTOR_CAPTURE_DIR", "INFECTOR_", "INFECTOR_OTHER"])
            , (2, Gen.element ["XINFECTOR_RUN", "_INFECTOR_TRACE", "infector_trace", "INFECTOR"])
            , (1, Gen.string (Range.linear 1 6) Gen.alphaNum)
            ]

genMutantId :: PropertyT IO MutantId
genMutantId = do
    digits <- forAll (Gen.string (Range.singleton 16) Gen.hexit)
    evalEither (parseMutantId (Text.toLower (Text.pack digits)))

mutantIdOfDigits :: String -> IO MutantId
mutantIdOfDigits digits = either (\rejection -> assertFailure ("expected a mutant id, but got " <> show rejection)) pure (parseMutantId (Text.pack digits))
