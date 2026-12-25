{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | One suite as its capture gives it, the runs of its executable that a campaign starts, and what a finished run shows.
A value here that holds an environment has no 'Show' instance, since the environment holds inherited values.
-}
module Infector.Core.SuiteRun (
    ProcessEnding (..),
    SuiteSetup (..),
    SuiteRun (..),
    baselineRun,
    mutantRun,
    observeMutantRun,
    observeRunEnding,
    processRunEnding,
    DeadlineRunEnding (..),
    deadlineRunEnding,
    runEndingOf,
    outputLimitBytes,
    polledEnding,
    deadlineUnder,
    deadlineMicroseconds,
) where

import Data.Kind (Type)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ratio ((%))
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.CampaignFailure (CampaignFailure (ForeignTracedName))
import Infector.Core.CaptureProtocol (isInfectorName)
import Infector.Core.CommandLine (DeadlinePolicy, deadlineFactor, deadlineFloor, defaultDeadlinePolicy)
import Infector.Core.EnvironmentChange (VariableChange)
import Infector.Core.Interruption (InterruptingSignal)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy), interruptingSignalOf)
import Infector.Core.Result (RunEnding (ExceededOutputLimit, Failed, Passed, TimedOut), RunObservation (RunObservation), Witness (Unwitnessed, Witnessed))
import Infector.Core.Workspace (suiteCoverageFile, suiteTemporaryDirectory)
import Infector.Protocol.MutantIdentity (MutantId, renderMutantId)

{- | A test suite as cabal ran it, which its capture and the snapshot give.
It has no 'Show' instance, since its environment holds inherited values.
-}
type SuiteSetup :: Type
data SuiteSetup = SuiteSetup
    { setupExecutable :: FilePath
    , setupArguments :: [String]
    -- ^ The arguments after the executable, in their order.
    , setupWorkingDirectory :: FilePath
    , setupEnvironment :: Map String String
    -- ^ The snapshot with every change of cabal applied.
    , setupChanges :: Map Text VariableChange
    -- ^ Each variable that cabal changed, with its one change, as the report lists it.
    }

{- | One run of a suite's executable: the adapter starts the executable with these arguments in this directory and with exactly this environment.
The adapter gives the run no standard input.
The trace directory is where the plugin's probe records each mutant that the run reached.
It has no 'Show' instance, since its environment holds inherited values.
-}
type SuiteRun :: Type
data SuiteRun = SuiteRun
    { runExecutable :: FilePath
    , runArguments :: [String]
    , runWorkingDirectory :: FilePath
    , runEnvironment :: Map String String
    , runTraceDirectory :: FilePath
    }

{- | The baseline run of a suite, given its trace directory.
The run sets @INFECTOR_TRACE@, @TMPDIR@, and @HPCTIXFILE@ to its own paths after removing inherited @INFECTOR_@ names.
-}
baselineRun :: SuiteSetup -> FilePath -> SuiteRun
baselineRun setup trace =
    SuiteRun
        { runExecutable = setupExecutable setup
        , runArguments = setupArguments setup
        , runWorkingDirectory = setupWorkingDirectory setup
        , runEnvironment =
            Map.union
                (Map.fromList [("INFECTOR_TRACE", trace), ("TMPDIR", suiteTemporaryDirectory trace), ("HPCTIXFILE", suiteCoverageFile trace)])
                (Map.filterWithKey (\name _ -> not (isInfectorName name)) (setupEnvironment setup))
        , runTraceDirectory = trace
        }

{- | The run of a mutant in a suite, given the run's trace directory.
The environment is the one of the baseline run plus @INFECTOR_ACTIVE@ with the mutant's id in 16 lowercase hexadecimal digits.
-}
mutantRun :: SuiteSetup -> FilePath -> MutantId -> SuiteRun
mutantRun setup trace mutant = baseline{runEnvironment = Map.insert "INFECTOR_ACTIVE" (Text.unpack (renderMutantId mutant)) (runEnvironment baseline)}
  where
    baseline :: SuiteRun
    baseline = baselineRun setup trace

{- | What a finished run of a mutant in the suite with this id shows, from how its process ended and the names in its trace directory.
The run passed for the status 0 and failed for any other status or a signal.
It has a witness exactly when the mutant's id, in 16 lowercase hexadecimal digits, is among the names.
Only the active mutant's guard writes during the run, so the trace directory holds nothing or exactly that id.
Any other name fails with @ForeignTracedName@, an infrastructure error, which names the first other name in ascending order.
-}
observeMutantRun :: MutantId -> Text -> ProcessEnding -> [FilePath] -> Either CampaignFailure RunObservation
observeMutantRun mutant suite = observeRunEnding mutant suite . processRunEnding

-- | Attach the active mutant's witness to the run ending, rejecting any other mutant's trace.
observeRunEnding :: MutantId -> Text -> RunEnding -> [FilePath] -> Either CampaignFailure RunObservation
observeRunEnding mutant suite runEnding names = case sort (filter (/= active) names) of
    other : _ -> Left (ForeignTracedName mutant suite other)
    [] -> Right (RunObservation runEnding witness)
  where
    active :: FilePath
    active = Text.unpack (renderMutantId mutant)

    witness :: Witness
    witness
        | active `elem` names = Witnessed
        | otherwise = Unwitnessed

-- | A zero exit status passes the suite, while any other status or signal fails it.
processRunEnding :: ProcessEnding -> RunEnding
processRunEnding ending = case ending of
    ExitedWith 0 -> Passed
    _ -> Failed

-- | How a suite's run with a deadline ended, as the interpreter answers it.
type DeadlineRunEnding :: Type
data DeadlineRunEnding
    = -- | The run ended this way, and no interrupting signal ended its process.
      RunEndedAs RunEnding
    | {- | This interrupting signal ended the run's process.
      A signal to a whole process group or session may reach the suite before infector records it, so the run proves nothing that a later campaign may take.
      -}
      RunEndedBySignal InterruptingSignal
    deriving stock (Eq, Show)

-- | The ending of a run with a deadline whose process ended this way.
deadlineRunEnding :: ProcessEnding -> DeadlineRunEnding
deadlineRunEnding ending = maybe (RunEndedAs (processRunEnding ending)) RunEndedBySignal (interruptingSignalOf ending)

-- | The run's ending that its observation takes, where an interrupting signal fails the suite, as every signal does.
runEndingOf :: DeadlineRunEnding -> RunEnding
runEndingOf ending = case ending of
    RunEndedAs runEnding -> runEnding
    RunEndedBySignal _ -> Failed

{- | The cap in bytes on the two output files of one run with a deadline, taken together: 64 mebibytes.
The tool's own code fixes it, so the journal's @tool@ input covers it.
-}
outputLimitBytes :: Integer
outputLimitBytes = 67108864

{- | What a poll decides for a running suite from its deadline in microseconds, the nanoseconds since its start, and the bytes of both output files.
A run at or past its deadline timed out, whatever it wrote, since @timeout@ outranks @output-limit@ among the verdicts.
Any other run beyond the cap exceeded the output limit, and every other run goes on.
-}
polledEnding :: Int -> Integer -> Integer -> Maybe RunEnding
polledEnding deadline elapsed captured
    | elapsed >= 1000 * toInteger deadline = Just TimedOut
    | captured > outputLimitBytes = Just ExceededOutputLimit
    | otherwise = Nothing

{- | A suite's deadline in microseconds under this policy, from the nanoseconds of the suite's slower baseline.
It's the larger of the policy's floor and its factor times the baseline, rounded up to a whole microsecond.
The largest 'Int' caps it.
-}
deadlineUnder :: DeadlinePolicy -> Integer -> Int
deadlineUnder policy nanoseconds = fromInteger (min (toInteger (maxBound :: Int)) (max (deadlineFloor policy) (ceiling (deadlineFactor policy * (nanoseconds % 1000)))))

-- | A suite's deadline under the policy of a campaign without a timeout option.
deadlineMicroseconds :: Integer -> Int
deadlineMicroseconds = deadlineUnder defaultDeadlinePolicy
