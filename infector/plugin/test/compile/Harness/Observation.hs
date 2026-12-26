{-# LANGUAGE DerivingStrategies #-}

{- | Observations of runs of a linked program, and the oracle that compares two of them.
An observation is a finished run with its exit code and both output streams, or a run that passed its deadline.
The oracle names the first difference of two observations, and it never calls a run that passed its deadline equal to another observation.
-}
module Harness.Observation (
    Observation (..),
    Deadline (..),
    comparisonDeadline,
    probeDeadline,
    observeRun,
    observeRuns,
    RunInPair (..),
    Difference (..),
    firstDifference,
) where

import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, readMVar)
import Control.Exception (SomeException, bracketOnError, mask_, throwIO, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Kind (Type)
import System.Exit (ExitCode)
import System.IO (Handle, hClose)
import System.Process (CreateProcess (env, std_err, std_in, std_out), StdStream (CreatePipe), proc, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)

{- | How a run of an executable ended for its observer.
The type has no 'Eq' instance, so two observations compare through 'firstDifference' alone, which never calls a run that passed its deadline equal to anything.
-}
type Observation :: Type
data Observation
    = -- | The run ended by itself with this exit code, and the bytes that it wrote to standard output and to standard error, with no decoding.
      Finished ExitCode ByteString ByteString
    | -- | The run passed its deadline, and the observer ended it.
      PassedDeadline
    deriving stock (Show)

{- | How long a run may take, in microseconds, before its observer ends it.
A deadline of zero or less has passed when the run starts.
-}
type Deadline :: Type
newtype Deadline = Deadline Int
    deriving stock (Eq, Show)

{- | The deadline of every run that a comparison observes: one minute, far more than a fixture's run needs at either optimisation level.
The tests of the deadline itself use a deadline of their own, a fraction of a second.
-}
comparisonDeadline :: Deadline
comparisonDeadline = Deadline 60000000

{- | The deadline of a run that a test expects to loop or to end at once: ten seconds.
Every run that ended needed less than half a second on macOS arm64 while 73 runs shared 18 cores, so the deadline is 20 times that bound.
A passing test waits for this deadline, so it's shorter than 'comparisonDeadline'.
-}
probeDeadline :: Deadline
probeDeadline = Deadline 10000000

{- | Runs the executable with these arguments and exactly this environment, and observes how the run ends.
The child inherits no variable and gets an empty standard input, and the observer reads the bytes of both of its output streams in full, with no decoding.
A run that ends by itself before the deadline gives 'Finished' with its exit code and both streams.
When the deadline passes first, the observer sends the child the termination signal and waits until the child has ended.
The observation is then 'PassedDeadline', and the child's own process no longer exists when the function returns.
A deadline that isn't positive has passed at once, so the observer ends the child at once and gives 'PassedDeadline' the same way.
The deadline covers the reading of both streams too.
A child that exits while a process that it started holds a stream open thus gives 'PassedDeadline' once the deadline passes.
The observer ends the child alone and never a process that the child started.
A child that ignores the termination signal is outside this contract, and the observer may then wait for it without end.
-}
observeRun :: Deadline -> FilePath -> [String] -> [(String, String)] -> IO Observation
observeRun (Deadline limit) executable arguments environment =
    withCreateProcess (proc executable arguments){env = Just environment, std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe} $
        \input output errors process -> case (input, output, errors) of
            (Just inputHandle, Just outputHandle, Just errorHandle) -> do
                hClose inputHandle
                outputReader <- readToEnd outputHandle
                errorReader <- readToEnd errorHandle
                ended <-
                    if limit > 0
                        then timeout limit (Finished <$> waitForProcess process <*> awaitThread outputReader <*> awaitThread errorReader)
                        else pure Nothing
                case ended of
                    Just observation -> pure observation
                    Nothing -> do
                        terminateProcess process
                        _ <- waitForProcess process
                        traverse_ (killThread . fst) [outputReader, errorReader]
                        pure PassedDeadline
            _ -> ioError (userError "the observer got no pipe to the child")

{- | Runs each executable with its arguments as 'observeRun' does, all at the same time, and gives the observations in the order of the runs.
Each run has the whole deadline from its own start, so runs that pass it cost the observer one deadline together, whatever their count.
An exception reaches the caller after every child that still runs got the termination signal, also when it arrives between two starts.
-}
observeRuns :: Deadline -> [(FilePath, [String])] -> [(String, String)] -> IO [Observation]
observeRuns deadline runs environment = observeAfter [] runs
  where
    observeAfter :: [(ThreadId, MVar (Either SomeException Observation))] -> [(FilePath, [String])] -> IO [Observation]
    observeAfter observers [] = traverse awaitThread (reverse observers)
    observeAfter observers ((executable, arguments) : later) =
        bracketOnError
            (inThread (observeRun deadline executable arguments environment))
            (\(thread, result) -> killThread thread *> readMVar result)
            (\observer -> observeAfter (observer : observers) later)

{- | A thread that reads the bytes of a handle to its end with no decoding.
Each stream gets a reader of its own, so a child that fills one pipe can't block the reading of the other.
-}
readToEnd :: Handle -> IO (ThreadId, MVar (Either SomeException ByteString))
readToEnd = inThread . ByteString.hGetContents

{- | A thread that runs the action, with the variable that receives the action's result or its exception.
An exception can interrupt the action even when the caller masks exceptions, so 'killThread' and the deadline of a run work there too.
-}
inThread :: IO a -> IO (ThreadId, MVar (Either SomeException a))
inThread action = do
    result <- newEmptyMVar
    thread <- mask_ (forkIOWithUnmask (\unmask -> try (unmask action) >>= putMVar result))
    pure (thread, result)

-- | The result of the thread's action, or its exception again.
awaitThread :: (ThreadId, MVar (Either SomeException a)) -> IO a
awaitThread (_, result) = readMVar result >>= either throwIO pure

-- | One of the two runs that 'firstDifference' compares, in the order of its arguments.
type RunInPair :: Type
data RunInPair = FirstRun | SecondRun
    deriving stock (Eq, Show)

-- | The first way in which two observations differ, as a failing test prints it.
type Difference :: Type
data Difference
    = -- | This run passed its deadline, the first one when both did, so the pair can't count as equal.
      DeadlinePassed RunInPair
    | -- | The exit codes of the first and the second run.
      ExitCodesDiffer ExitCode ExitCode
    | -- | The standard outputs of the first and the second run.
      OutputsDiffer ByteString ByteString
    | -- | The standard errors of the first and the second run.
      ErrorsDiffer ByteString ByteString
    deriving stock (Eq, Show)

{- | Nothing for two equal observations, or else their first difference.
It compares in a fixed order: a passed deadline, then the exit code, the bytes of standard output, and the bytes of standard error.
Two outputs that differ in bytes that aren't UTF-8 alone thus differ.
The oracle holds the two streams apart, so it can't tell the order between a write to standard output and a write to standard error.
A run that passed its deadline differs from every observation, another such run included.
-}
firstDifference :: Observation -> Observation -> Maybe Difference
firstDifference PassedDeadline _ = Just (DeadlinePassed FirstRun)
firstDifference _ PassedDeadline = Just (DeadlinePassed SecondRun)
firstDifference (Finished code output errors) (Finished otherCode otherOutput otherErrors)
    | code /= otherCode = Just (ExitCodesDiffer code otherCode)
    | output /= otherOutput = Just (OutputsDiffer output otherOutput)
    | errors /= otherErrors = Just (ErrorsDiffer errors otherErrors)
    | otherwise = Nothing
