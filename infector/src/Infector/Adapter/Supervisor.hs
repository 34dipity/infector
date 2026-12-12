{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE DerivingStrategies #-}

{- | The record of the signal that interrupts a campaign, and the supervision of the campaign's child processes.
The record is an explicit capability: whoever holds the supervisor can record a signal, and every wait that it supervises notices the record.

Each child leads a process group of its own, and the supervisor keeps the group of every child that it hasn't reaped.
The supervisor signals a group only before it reaps the group's leader, so the group's id can't belong to another group yet.
A wait polls the child, and a poll that finds the record set ends the child's group as the child's 'Ending' says, reaps the child, and throws 'Interruption'.
A child that ended while the record held a signal counts as interrupted too, since the signal may have reached it as well.
A building child's group gets @SIGTERM@ first and @SIGKILL@ only after a grace, and every other child's group gets @SIGKILL@ at once.
-}
module Infector.Adapter.Supervisor (
    Supervisor,
    newSupervisor,
    newSupervisorWithGrace,
    recordSignal,
    endChildren,
    Interruption (Interruption),
    interruptIfRecorded,
    Ending (..),
    Child,
    startChild,
    watchChild,
    awaitChild,
    endChild,
    capturedText,
    retryUntil,
    platformSignal,
    installInterruptHandlers,
    endWith,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVarMasked, modifyMVarMasked_, newEmptyMVar, newMVar, putMVar, takeMVar, tryTakeMVar, withMVarMasked)
import Control.Exception (Exception, IOException, evaluate, finally, mask, onException, throwIO, try, tryJust)
import Control.Monad (guard, unless, void, when)
import Data.Bool (bool)
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Kind (Type)
import Data.Maybe (isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import Foreign.C.Types (CInt (CInt))
import Foreign.Ptr (FunPtr)
import GHC.Clock (getMonotonicTimeNSec)
import Infector.Core.ExitStatus (ExitStatus (Interrupted), exitStatusCode)
import Infector.Core.Interruption (InterruptingSignal (Hangup, Interrupt, Terminate))
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)
import System.IO (Handle, IOMode (ReadWriteMode), hGetContents, withBinaryFile)
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.Signals (Handler (Catch), Signal, installHandler, sigHUP, sigINT, sigKILL, sigTERM, signalProcessGroup)
import System.Posix.Types (ProcessID)
import System.Process (CreateProcess (close_fds, create_group, new_session, std_err, std_in, std_out), ProcessHandle, StdStream (CreatePipe, UseHandle), createProcess, getPid, getProcessExitCode, waitForProcess)

-- | The record of the first interrupting signal, the process groups of the children that the supervisor hasn't reaped, and the grace of a building child.
type Supervisor :: Type
data Supervisor = Supervisor
    { supervisorRecord :: IORef (Maybe InterruptingSignal)
    , supervisorGroups :: MVar (Set ProcessID)
    , supervisorGrace :: Int
    -- ^ The microseconds that a building child gets after @SIGTERM@ before its group gets @SIGKILL@.
    }

-- | A supervisor with an empty record, no child, and a grace of two seconds for a building child.
newSupervisor :: IO Supervisor
newSupervisor = newSupervisorWithGrace buildingGrace

-- | A supervisor with an empty record, no child, and this grace in microseconds for a building child.
newSupervisorWithGrace :: Int -> IO Supervisor
newSupervisorWithGrace grace = Supervisor <$> newIORef Nothing <*> newMVar Set.empty <*> pure grace

{- | Two seconds, which a building child gets to end by @SIGTERM@.
In interruptions of parsec's cold build, cabal ended within a tenth of a second of @SIGTERM@ and left no compiler behind.
The grace leaves room for a loaded machine and still bounds the delay of an interruption.
-}
buildingGrace :: Int
buildingGrace = 2000000

-- | How the supervisor ends a child's group for the record or a failure of the wait.
type Ending :: Type
data Ending
    = -- | @SIGKILL@ at once, for a suite's run and for a helper that writes nothing into a build directory.
      KilledAtOnce
    | -- | @SIGTERM@ first and @SIGKILL@ only after the supervisor's grace, for cabal, which writes into a build directory that a later build trusts.
      TerminatedFirst

-- | Records the signal unless the record already holds one, and answers whether it recorded this one.
recordSignal :: Supervisor -> InterruptingSignal -> IO Bool
recordSignal supervisor signal = atomicModifyIORef' (supervisorRecord supervisor) $ \recorded -> case recorded of
    Nothing -> (Just signal, True)
    Just _ -> (recorded, False)

{- | Ends the group of every child that the supervisor hasn't reaped with @SIGKILL@, for a second signal just before the process ends.
A building child's group in its grace gets @SIGKILL@ too.
-}
endChildren :: Supervisor -> IO ()
endChildren supervisor = withMVarMasked (supervisorGroups supervisor) (traverse_ killGroup)

{- | The end of a supervised wait by the recorded signal.
The interpreter turns it into the interrupted answer of the request that waited, so it never leaves the request.
-}
type Interruption :: Type
newtype Interruption = Interruption InterruptingSignal
    deriving stock (Show)

instance Exception Interruption

-- | Throws 'Interruption' when the record holds a signal, so a wait that would start answers before it starts.
interruptIfRecorded :: Supervisor -> IO ()
interruptIfRecorded supervisor = readIORef (supervisorRecord supervisor) >>= traverse_ (throwIO . Interruption)

-- | A child that the supervisor started, which leads a process group of its own, with the way that its group ends.
type Child :: Type
data Child = Child Ending ProcessHandle ProcessID

{- | Starts the child in a process group of its own and gives its standard output's handle when the command asks for a pipe.
A command that asks for a session of its own gets one, which is also a group of its own.
The child inherits only its three standard streams.
The start throws 'Interruption' instead when the record holds a signal, and the check and the start hold the lock that 'endChildren' takes.
A failure to start reaches the caller as the start's own exception.
-}
startChild :: Supervisor -> Ending -> CreateProcess -> IO (Maybe Handle, Child)
startChild supervisor ending command = modifyMVarMasked (supervisorGroups supervisor) $ \live -> do
    interruptIfRecorded supervisor
    (_, output, _, process) <- createProcess command{create_group = not (new_session command), close_fds = True}
    leader <- getPid process
    case leader of
        Just group -> pure (Set.insert group live, (output, Child ending process group))
        Nothing -> waitForProcess process >> ioError (userError "the started child has no process id")

{- | Waits for the child and gives its exit code, or this action's value once a poll finds the child still running and the action gives one.
The action may end the child with 'endChild' before it gives its value.
The record ends the wait as the module's description says, and any other exception ends the child's group before it goes on.
The polls start a tenth of a millisecond apart and double their distance up to ten milliseconds.
-}
watchChild :: forall a. Supervisor -> Child -> IO (Maybe a) -> (ExitCode -> a) -> IO a
watchChild supervisor child expired ended = mask $ \restore -> poll restore 100 `onException` endChild supervisor child
  where
    poll :: (forall b. IO b -> IO b) -> Int -> IO a
    poll restore pause = do
        code <- reap
        recorded <- readIORef (supervisorRecord supervisor)
        case (recorded, code) of
            (Just signal, _) -> endChild supervisor child >> throwIO (Interruption signal)
            (Nothing, Just exit) -> pure (ended exit)
            (Nothing, Nothing) -> expired >>= maybe (restore (threadDelay pause) >> poll restore (min 10000 (2 * pause))) pure

    reap :: IO (Maybe ExitCode)
    reap = reapChild supervisor child

-- | The child's exit code once it ended, which reaps it and takes its group out of the supervisor's groups.
reapChild :: Supervisor -> Child -> IO (Maybe ExitCode)
reapChild supervisor (Child _ process group) = modifyMVarMasked (supervisorGroups supervisor) $ \live -> do
    code <- getProcessExitCode process
    pure (maybe live (const (Set.delete group live)) code, code)

-- | Waits for the child without a deadline and gives its exit code.
awaitChild :: Supervisor -> Child -> IO ExitCode
awaitChild supervisor child = watchChild supervisor child (pure Nothing) id

{- | Ends the child's group as its ending says, unless the supervisor already reaped the child, and reaps it.
A building child's group gets @SIGTERM@, and the supervisor polls the child as a wait does until the child ended or the grace passed.
Only a child still unreaped after the grace gets @SIGKILL@ for its group, so the supervisor never signals a group after its leader's reap.
Any exception during the grace still ends the group with @SIGKILL@ before it goes on.
-}
endChild :: Supervisor -> Child -> IO ()
endChild supervisor child@(Child ending process group) = graceful `finally` (killUnreaped >> void (waitForProcess process))
  where
    graceful :: IO ()
    graceful = case ending of
        KilledAtOnce -> pure ()
        TerminatedFirst -> do
            withMVarMasked (supervisorGroups supervisor) $ \live -> when (Set.member group live) (signalGroup sigTERM group)
            start <- getMonotonicTimeNSec
            awaitUntil (start + 1000 * fromIntegral (supervisorGrace supervisor)) 100

    awaitUntil :: Word64 -> Int -> IO ()
    awaitUntil deadline pause = do
        code <- reapChild supervisor child
        now <- getMonotonicTimeNSec
        when (isNothing code && now < deadline) (threadDelay pause >> awaitUntil deadline (min 10000 (2 * pause)))

    killUnreaped :: IO ()
    killUnreaped = modifyMVarMasked_ (supervisorGroups supervisor) $ \live ->
        if Set.member group live then Set.delete group live <$ killGroup group else pure live

-- | Sends the group @SIGKILL@, as 'signalGroup' sends a signal.
killGroup :: ProcessID -> IO ()
killGroup = signalGroup sigKILL

{- | Sends the group the signal, where a group without a process to signal is already done.
For a group whose only members are zombies, such as a leader that ended before its reap, macOS refuses the signal as not permitted instead of naming the group missing.
-}
signalGroup :: Signal -> ProcessID -> IO ()
signalGroup signal group = void (tryJust (\failure -> guard (isDoesNotExistError failure || isPermissionError failure)) (signalProcessGroup signal group))

{- | Runs the command as a supervised child and gives its exit code and its whole standard output, decoded as the locale says.
Its standard input and standard error are @\/dev\/null@.
A thread reads the output while the supervisor waits, so a child that writes much never blocks on a full pipe.
-}
capturedText :: Supervisor -> Ending -> CreateProcess -> IO (ExitCode, String)
capturedText supervisor ending command =
    withOutput supervisor ending command $ \output child -> do
        text <- newEmptyMVar
        _ <- forkIO (try @IOException (hGetContents output >>= \whole -> whole <$ evaluate (length whole)) >>= putMVar text)
        code <- awaitChild supervisor child `onException` takeMVar text
        (code,) <$> (takeMVar text >>= either throwIO pure)

-- | Starts the command as a supervised child with @\/dev\/null@ as its standard input and standard error, and a pipe as its standard output, which the action gets.
withOutput :: Supervisor -> Ending -> CreateProcess -> (Handle -> Child -> IO r) -> IO r
withOutput supervisor ending command action =
    withBinaryFile "/dev/null" ReadWriteMode $ \empty -> do
        (output, child) <- startChild supervisor ending command{std_in = UseHandle empty, std_out = CreatePipe, std_err = UseHandle empty}
        maybe (endChild supervisor child >> ioError (userError "the started child has no output pipe")) (`action` child) output

-- | Polls the action until it gives a value, as a wait for a child polls, where the record ends the polls with 'Interruption' before any poll.
pollUntil :: Supervisor -> IO (Maybe a) -> IO a
pollUntil supervisor attempt = go 100
  where
    go pause = do
        interruptIfRecorded supervisor
        attempt >>= maybe (threadDelay pause >> go (min 10000 (2 * pause))) pure

{- | Tries the action until it succeeds, as 'pollUntil' does.
The announcement runs once, after the first try that failed.
-}
retryUntil :: Supervisor -> IO () -> IO Bool -> IO ()
retryUntil supervisor announce attempt = do
    interruptIfRecorded supervisor
    done <- attempt
    unless done (announce >> pollUntil supervisor (bool Nothing (Just ()) <$> attempt))

-- | The platform's number of an interrupting signal.
platformSignal :: InterruptingSignal -> Signal
platformSignal signal = case signal of
    Hangup -> sigHUP
    Interrupt -> sigINT
    Terminate -> sigTERM

{- | Installs a handler for each interrupting signal, which records the first signal.
A later signal ends the group of every child that runs and then ends the process by that signal at once.
@SIGHUP@ and @SIGTERM@ stay ignored when the process started with them ignored, as under @nohup@.
GHC's runtime has already replaced the disposition of @SIGINT@ that the process started with, so @SIGINT@ always gets the handler.
The check of an inherited disposition ignores the signal until the handler takes its place, so the check loses a signal that arrives in that instant.
-}
installInterruptHandlers :: Supervisor -> IO ()
installInterruptHandlers supervisor = for_ [minBound .. maxBound] $ \signal -> do
    kept <- case signal of
        Interrupt -> pure False
        _ -> (== ignoredDisposition) <$> setDisposition (platformSignal signal) ignoredDisposition
    unless kept (void (installHandler (platformSignal signal) (Catch (onSignal signal)) Nothing))
  where
    onSignal :: InterruptingSignal -> IO ()
    onSignal signal = do
        first <- recordSignal supervisor signal
        unless first (endChildren supervisor >> shutdownHaskellAndSignal (platformSignal signal) 1)

foreign import capi unsafe "signal.h value SIG_IGN" ignoredDisposition :: FunPtr (CInt -> IO ())

foreign import capi unsafe "signal.h signal" setDisposition :: CInt -> FunPtr (CInt -> IO ()) -> IO (FunPtr (CInt -> IO ()))

{- | Ends the process with the status, where an interrupted campaign ends by its signal's default action.
GHC's runtime restores the signal's default disposition, raises the signal, and exits with 255 only if the signal didn't end the process.
-}
endWith :: ExitStatus -> IO a
endWith status = case status of
    Interrupted signal -> shutdownHaskellAndSignal (platformSignal signal) 0 >> exitWith (ExitFailure 255)
    _ -> exitWith (if exitStatusCode status == 0 then ExitSuccess else ExitFailure (exitStatusCode status))

-- | The runtime's shutdown that ends the process by a signal, where a fast exit skips the runtime's own shutdown.
foreign import ccall "shutdownHaskellAndSignal" shutdownHaskellAndSignal :: CInt -> CInt -> IO ()
