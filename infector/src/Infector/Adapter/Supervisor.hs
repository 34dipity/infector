{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE DerivingStrategies #-}

{- | The record of the signal that interrupts a campaign, and the supervision of the campaign's child processes.
The record is an explicit capability: whoever holds the supervisor can record a signal, and every wait that it supervises notices the record.
The supervisor reads the monotonic clock through a capability of its own as well, which a test controls.

Each child leads a process group of its own, and the supervisor keeps the group of every child that it hasn't reaped.
The supervisor signals a group only before it reaps the group's leader, so the group's id can't belong to another group yet.
A wait polls the child, and a poll that finds the record set ends the child's group as the child's 'Ending' says, reaps the child, and throws 'Interruption'.
A child that ended while the record held a signal counts as interrupted too, since the signal may have reached it as well.
A child that an interrupting signal ended counts as interrupted as well when the record gets a signal within a twentieth of a second after the child's reap.
A building child gets @SIGTERM@ and a grace period before @SIGKILL@.
Every other child gets @SIGKILL@ at once.

A guarded supervisor starts each command through a guard, a process of infector's own executable that 'commandGuard' runs.
The supervisor reaps the guard.
The guard signals the group on request and when the supervisor's end of the socket closes.
The guard learns of the command's end without reaping it, sends the group @SIGKILL@, reaps the command, and reports its exit code.
The end of the campaign closes the socket, even by @SIGKILL@, so the guard then ends the command's group as well.
A guard that ends without its report fails the wait with 'GuardFailure', which is no 'IOException', so no request takes it for the command's own outcome.
-}
module Infector.Adapter.Supervisor (
    Supervisor,
    newSupervisor,
    newSupervisorWithGrace,
    newSupervisorWith,
    newGuardedSupervisor,
    GuardFailure (GuardFailure),
    commandGuard,
    clockReading,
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
    exitCodeNumber,
    capturedText,
    diagnosedText,
    retryUntil,
    platformSignal,
    installInterruptHandlers,
    resetChildSignal,
    endWith,
) where

import Control.Applicative ((<|>))
import Control.Concurrent (ThreadId, forkIO, killThread, threadDelay, threadWaitRead)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVarMasked, modifyMVarMasked_, modifyMVar_, newEmptyMVar, newMVar, putMVar, tryTakeMVar, withMVar, withMVarMasked)
import Control.Exception (Exception, IOException, SomeException, bracket, evaluate, finally, handle, mask, mask_, onException, throwIO, try, tryJust, uninterruptibleMask_)
import Control.Monad (guard, unless, void, when)
import Data.Bool (bool)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Kind (Type)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Unique (Unique, newUnique)
import Data.Word (Word64)
import Foreign.C.Error (errnoToIOError, throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (CInt))
import Foreign.Ptr (FunPtr)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.IO.Exception (IOException (ioe_errno))
import Infector.Adapter.GuardProtocol (
    GuardedCommand (GuardedCommand, guardedArguments, guardedDirectory, guardedExecutable, guardedSession),
    StartReply (FailedToStart, NoReply, Started),
    closeQuietly,
    controlPair,
    exitReport,
    failedStartReply,
    guardArguments,
    guardedCommandOf,
    isControlSocket,
    killRequest,
    leaderEnded,
    readExitReport,
    readStartReply,
    receiveBytes,
    sendBytes,
    startRequest,
    startedReply,
    terminateRequest,
 )
import Infector.Core.Duration (Nanoseconds (Nanoseconds))
import Infector.Core.ExitStatus (ExitStatus (Interrupted), ProcessEnd (EndBySignal, ExitWithStatus), ProcessPlace, processEnd, processPlace)
import Infector.Core.Interruption (Delivery (SecondSignal), InterruptingSignal (Hangup, Interrupt, Quit, Terminate), MonotonicTime (MonotonicTime), RecordedSignal (recordedSignal), recordDelivery)
import Infector.Core.Pipeline (relayedError, relayedErrorLimit)
import Infector.Core.ProcessEnding (endingOfCode, interruptingSignalOf)
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitSuccess, exitWith)
import System.IO (Handle, IOMode (ReadMode, ReadWriteMode), hClose, hFlush, hGetContents, hSetEncoding, mkTextEncoding, stderr, withBinaryFile)
import System.IO.Error (isDoesNotExistError, isPermissionError)
import System.Posix.IO (FdOption (NonBlockingRead), fdToHandle, setFdOption)
import System.Posix.Process (exitImmediately, getProcessID)
import System.Posix.Signals (Handler (Catch, Default), Signal, installHandler, sigCHLD, sigHUP, sigINT, sigKILL, sigQUIT, sigTERM, signalProcessGroup)
import System.Posix.Types (Fd (Fd), ProcessID)
import System.Process (CmdSpec (RawCommand, ShellCommand), CreateProcess (close_fds, cmdspec, create_group, cwd, env, new_session, std_err, std_in, std_out), ProcessHandle, StdStream (CreatePipe, UseHandle), createPipe, createProcess, getPid, getProcessExitCode, proc, waitForProcess)
import System.Timeout (timeout)

{- | The first interrupting signal, the active commands, the grace period for builds, the clock, and the guard.
Each start has a unique key so repeated cleanup can't affect a later child with the same process ID.
-}
type Supervisor :: Type
data Supervisor = Supervisor
    { supervisorRecord :: IORef (Maybe RecordedSignal)
    , supervisorGroups :: MVar (Map Unique (Signal -> IO ()))
    , supervisorGrace :: Int
    -- ^ The microseconds that a building child gets after @SIGTERM@ before its group gets @SIGKILL@.
    , supervisorClock :: IO MonotonicTime
    -- ^ The monotonic clock, which the record, the grace, the wait for a late record, and a run's deadline read.
    , supervisorGuard :: Maybe (IO FilePath)
    -- ^ How to locate the guard executable, or nothing for a supervisor that starts commands directly.
    }

-- | A supervisor with an empty record, no child, a grace of two seconds for a building child, and the system's monotonic clock.
newSupervisor :: IO Supervisor
newSupervisor = newSupervisorWithGrace (MonotonicTime <$> getMonotonicTimeNSec)

-- | A supervisor with an empty record, no child, a grace of two seconds for a building child, and this monotonic clock.
newSupervisorWithGrace :: IO MonotonicTime -> IO Supervisor
newSupervisorWithGrace = newSupervisorWith buildingGrace

-- | A supervisor with an empty record, no child, this grace in microseconds for a building child, and this monotonic clock.
newSupervisorWith :: Int -> IO MonotonicTime -> IO Supervisor
newSupervisorWith grace clock = Supervisor <$> newIORef Nothing <*> newMVar Map.empty <*> pure grace <*> pure clock <*> pure Nothing

{- | A supervisor that starts each command through a guard.
The action supplies the absolute path of a matching infector executable when a command needs to start.
Help and usage errors need no executable lookup.
-}
newGuardedSupervisor :: IO FilePath -> IO Supervisor
newGuardedSupervisor infector = (\supervisor -> supervisor{supervisorGuard = Just infector}) <$> newSupervisor

{- | Two seconds, which a building child gets to end by @SIGTERM@.
In interruptions of parsec's cold build, cabal ended within a tenth of a second of @SIGTERM@ and left no compiler behind.
The grace leaves room for a loaded machine and still bounds the delay of an interruption.
-}
buildingGrace :: Int
buildingGrace = 2000000

-- | A reading of the supervisor's clock.
clockReading :: Supervisor -> IO Nanoseconds
clockReading supervisor = (\(MonotonicTime reading) -> Nanoseconds (toInteger reading)) <$> supervisorClock supervisor

-- | How the supervisor ends a child's group for the record or a failure of the wait.
type Ending :: Type
data Ending
    = -- | @SIGKILL@ at once, for a suite's run and for a helper that writes nothing into a build directory.
      KilledAtOnce
    | -- | @SIGTERM@ first and @SIGKILL@ only after the supervisor's grace, for cabal, which writes into a build directory that a later build trusts.
      TerminatedFirst

{- | Records the signal with the clock's reading unless the record already holds one.
For a second signal, as 'recordDelivery' decides, it ends every child's group and answers the signal, by which the process then has to end.
For any other signal it answers nothing.
-}
recordSignal :: Supervisor -> InterruptingSignal -> IO (Maybe InterruptingSignal)
recordSignal supervisor signal = do
    now <- supervisorClock supervisor
    delivery <- atomicModifyIORef' (supervisorRecord supervisor) (recordDelivery now signal)
    if delivery == SecondSignal then Just signal <$ endChildren supervisor else pure Nothing

{- | Ends the group of every child that the supervisor hasn't reaped with @SIGKILL@, for a second signal just before the process ends.
A building child's group in its grace gets @SIGKILL@ too.
-}
endChildren :: Supervisor -> IO ()
endChildren supervisor = withMVarMasked (supervisorGroups supervisor) (traverse_ ($ sigKILL))

{- | The end of a supervised wait by the recorded signal.
The interpreter turns it into the interrupted answer of the request that waited, so it never leaves the request.
-}
type Interruption :: Type
newtype Interruption = Interruption InterruptingSignal
    deriving stock (Show)

instance Exception Interruption

-- | Throws 'Interruption' when the record holds a signal, so a wait that would start answers before it starts.
interruptIfRecorded :: Supervisor -> IO ()
interruptIfRecorded supervisor = readIORef (supervisorRecord supervisor) >>= traverse_ (throwIO . Interruption . recordedSignal)

{- | A child that the supervisor started, which leads a process group of its own, with the way that its group ends.
The handle refers to the process the supervisor reaps, either the command or its guard.
-}
type Child :: Type
data Child = Child Ending ProcessHandle Unique Control

-- | How the supervisor controls a command's group, which it does only under its lock and only while it keeps the child.
type Control :: Type
data Control = Control
    { controlSignal :: Signal -> IO ()
    -- ^ Sends the command's group the signal, or asks the guard to.
    , controlOutcome :: ExitCode -> IO (Maybe ExitCode)
    -- ^ The command's exit code from the exit code of the reaped process, or nothing when its guard failed.
    , controlRelease :: IO ()
    -- ^ Closes the supervisor's end of the control socket, after which the guard ends the command's group.
    }

-- | The control of a command that the supervisor started itself, whose process ID is also its group's.
directControl :: ProcessID -> Control
directControl group = Control (`signalGroup` group) (pure . Just) (pure ())

{- | The control of a guarded command through the supervisor's end of its control socket.
The end closes once, after which no request reaches the descriptor, so no request can reach a descriptor that the process opened again later.
-}
guardedControl :: Fd -> IO Control
guardedControl socket = do
    state <- newMVar (Left socket)
    pure
        Control
            { controlSignal = \signal -> withMVar state (either (\open -> void (sendBytes open (if signal == sigTERM then terminateRequest else killRequest))) (const (pure ())))
            , controlOutcome = \exit -> modifyMVar state $ \current -> case current of
                Left open -> do
                    report <- readExitReport open
                    closeQuietly open
                    let outcome = report <* guard (exit == ExitSuccess)
                    pure (Right outcome, outcome)
                Right outcome -> pure (current, outcome)
            , controlRelease = modifyMVar_ state (either (\open -> Right Nothing <$ closeQuietly open) (pure . Right))
            }

{- | A failure of a command's guard, which gave no valid answer or no report of the command's end.
It's no 'IOException', since no request may take it for the command's own outcome.
-}
type GuardFailure :: Type
data GuardFailure = GuardFailure
    deriving stock (Show)

instance Exception GuardFailure

{- | Starts the child in a process group of its own and gives its standard output's handle when the command asks for a pipe.
A command that asks for a session of its own gets one, which is also a group of its own.
The child inherits only its three standard streams.
A guarded supervisor starts the command through its guard as 'startGuarded' says.
The start throws 'Interruption' instead when the record holds a signal.
The check, the start, and the child's entry among the supervisor's children hold the lock that 'endChildren' takes.
A guarded start waits for the guard's reply only after it releases the lock, so other starts, waits, and 'endChildren' go on meanwhile.
A reply that the command didn't start, or no reply, drops the child's entry, closes the socket and the output, and reaps the guard.
A failure to start reaches the caller as the start's own exception.
-}
startChild :: Supervisor -> Ending -> CreateProcess -> IO (Maybe Handle, Child)
startChild supervisor ending command = mask_ $ do
    (output, child, awaitStart) <- modifyMVarMasked (supervisorGroups supervisor) $ \live -> do
        interruptIfRecorded supervisor
        (output, process, socket, awaitStart) <- case supervisorGuard supervisor of
            Nothing -> (\(_, output, _, process) -> (output, process, Nothing, pure ())) <$> createProcess command{create_group = not (new_session command), close_fds = True}
            Just locate -> do
                infector <- either (const (throwIO GuardFailure)) pure =<< try @IOException locate
                (output, process, socket, awaitStart) <- startGuarded infector command
                pure (output, process, Just socket, awaitStart)
        leader <- getPid process
        case leader of
            Just group -> do
                key <- newUnique
                control <- maybe (pure (directControl group)) guardedControl socket
                pure (Map.insert key (controlSignal control) live, (output, Child ending process key control, awaitStart))
            Nothing -> do
                traverse_ closeQuietly socket
                closeAndReap output process
                ioError (userError "the started child has no process id")
    (output, child) <$ (awaitStart `onException` abandon output child)
  where
    -- A contended lock can't interrupt the bookkeeping, so the entry and the socket never outlive a failed start.
    abandon :: Maybe Handle -> Child -> IO ()
    abandon output child@(Child _ process _ _) = do
        uninterruptibleMask_ (forgetChild supervisor child)
        closeAndReap output process

    closeAndReap :: Maybe Handle -> ProcessHandle -> IO ()
    closeAndReap output process = traverse_ hClose output `finally` void (waitForProcess process)

{- | Starts the guard and sends it the request that starts the command.
Returns the output handle, the guard's process handle, the supervisor's end of the socket, and the wait for the guard's reply.
The guard gets the command's environment, standard output, and standard error, and the control socket as its standard input.
The command gets @\/dev\/null@ as its standard input.
A failure of the guard's own start closes the socket and fails with 'GuardFailure'.
The wait fails when the command didn't start, with an 'IOException' with the failure's errno, and with 'GuardFailure' when the guard gave no valid reply.
-}
startGuarded :: FilePath -> CreateProcess -> IO (Maybe Handle, ProcessHandle, Fd, IO ())
startGuarded infector command = do
    (executable, arguments) <- case cmdspec command of
        RawCommand executable arguments -> pure (executable, arguments)
        ShellCommand _ -> throwIO GuardFailure
    (socket, guardEnd) <- controlPair
    let guarded :: GuardedCommand
        guarded = GuardedCommand{guardedSession = new_session command, guardedDirectory = cwd command, guardedExecutable = executable, guardedArguments = arguments}
        startGuard :: IO (Maybe Handle, ProcessHandle)
        startGuard = do
            control <- fdToHandle guardEnd `onException` closeQuietly guardEnd
            flip finally (hClose control) $
                (\(_, output, _, process) -> (output, process))
                    <$> createProcess (proc infector (guardArguments guarded)){env = env command, std_in = UseHandle control, std_out = std_out command, std_err = std_err command, close_fds = True, create_group = True}
    started <- try @IOException startGuard `onException` closeQuietly socket
    case started of
        Left _ -> closeQuietly socket >> throwIO GuardFailure
        Right (output, process) -> do
            sent <- sendBytes socket startRequest
            let awaitStart :: IO ()
                awaitStart = do
                    reply <- bool (pure NoReply) (readStartReply socket) sent
                    case reply of
                        Started -> pure ()
                        FailedToStart errno -> ioError (errnoToIOError "createProcess" errno Nothing (Just executable))
                        NoReply -> throwIO GuardFailure
            pure (output, process, socket, awaitStart)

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
        case (recordedSignal <$> recorded, code) of
            (Just signal, _) -> endChild supervisor child >> throwIO (Interruption signal)
            (Nothing, Just exit) -> awaitLateRecord restore exit >> pure (ended exit)
            (Nothing, Nothing) -> expired >>= maybe (restore (threadDelay pause) >> poll restore (min 10000 (2 * pause))) pure

    reap :: IO (Maybe ExitCode)
    reap = reapChild supervisor child

    {- A signal to a whole process group or session reaches the child and infector at once, and the child's end may come before infector's handler records the signal.
    A child that an interrupting signal ended thus gets a twentieth of a second on the supervisor's clock for the record, which then ends the wait.
    -}
    awaitLateRecord :: (forall b. IO b -> IO b) -> ExitCode -> IO ()
    awaitLateRecord restore exit = when (isJust (interruptingSignalOf (endingOfCode (exitCodeNumber exit)))) $ do
        MonotonicTime start <- supervisorClock supervisor
        let awaitUntil :: Int -> IO ()
            awaitUntil pause = do
                interruptIfRecorded supervisor
                MonotonicTime now <- supervisorClock supervisor
                when (now < start + lateRecordWindow) (restore (threadDelay pause) >> awaitUntil (min 10000 (2 * pause)))
        awaitUntil 100

-- | The nanoseconds that a wait gives the record after a child that an interrupting signal ended.
lateRecordWindow :: Word64
lateRecordWindow = 50000000

{- | The child's exit code once it ended, which reaps it and takes it out of the supervisor's children.
A guard that ended without its report fails with 'GuardFailure'.
-}
reapChild :: Supervisor -> Child -> IO (Maybe ExitCode)
reapChild supervisor child = reapOutcome supervisor child >>= traverse (maybe (throwIO GuardFailure) pure)

-- | The child's outcome once it ended, as 'reapChild' gives it, where a guard's failure gives nothing.
reapOutcome :: Supervisor -> Child -> IO (Maybe (Maybe ExitCode))
reapOutcome supervisor (Child _ process key control) = modifyMVarMasked (supervisorGroups supervisor) $ \live -> do
    code <- getProcessExitCode process
    case code of
        Nothing -> pure (live, Nothing)
        Just exit -> (Map.delete key live,) . Just <$> controlOutcome control exit

-- | Waits for the child without a deadline and gives its exit code.
awaitChild :: Supervisor -> Child -> IO ExitCode
awaitChild supervisor child = watchChild supervisor child (pure Nothing) id

{- | Ends the child's group as its ending says, unless the supervisor already reaped the child, and reaps it.
A building child's group gets @SIGTERM@, and the supervisor polls the child as a wait does until the child ended or the grace passed.
Only a child still unreaped after the grace gets @SIGKILL@ for its group, so the supervisor never signals a group after its leader's reap.
Any exception during the grace still ends the group with @SIGKILL@ before it goes on.
The supervisor closes its end of the socket after the last request.
Even a guard that missed the request then ends the group.
A guard that failed meanwhile changes nothing here, so the end never replaces the exception that ended a wait.
-}
endChild :: Supervisor -> Child -> IO ()
endChild supervisor child@(Child ending process key control) = graceful `finally` (forgetChild supervisor child >> void (waitForProcess process))
  where
    graceful :: IO ()
    graceful = case ending of
        KilledAtOnce -> pure ()
        TerminatedFirst -> do
            withMVarMasked (supervisorGroups supervisor) $ \live -> when (Map.member key live) (controlSignal control sigTERM)
            MonotonicTime start <- supervisorClock supervisor
            awaitUntil (start + 1000 * fromIntegral (supervisorGrace supervisor)) 100

    awaitUntil :: Word64 -> Int -> IO ()
    awaitUntil deadline pause = do
        outcome <- reapOutcome supervisor child
        MonotonicTime now <- supervisorClock supervisor
        when (isNothing outcome && now < deadline) (threadDelay pause >> awaitUntil deadline (min 10000 (2 * pause)))

-- | Sends the group of a child that the supervisor hasn't reaped @SIGKILL@, closes its end of the socket, and drops the child from the supervisor's children.
forgetChild :: Supervisor -> Child -> IO ()
forgetChild supervisor (Child _ _ key control) = modifyMVarMasked_ (supervisorGroups supervisor) $ \live ->
    if Map.member key live then Map.delete key live <$ (controlSignal control sigKILL >> controlRelease control) else pure live

-- | The number of an exit code as the operating system gives it, where a signal that ended the process is the signal's number negated.
exitCodeNumber :: ExitCode -> Int
exitCodeNumber code = case code of
    ExitSuccess -> 0
    ExitFailure number -> number

-- | Sends the group @SIGKILL@, as 'signalGroup' sends a signal.
killGroup :: ProcessID -> IO ()
killGroup = signalGroup sigKILL

{- | Sends the group the signal, where a group without a process to signal is already done.
For a group whose only members are zombies, such as a leader that ended before its reap, macOS refuses the signal as not permitted instead of naming the group missing.
-}
signalGroup :: Signal -> ProcessID -> IO ()
signalGroup signal group = void (tryJust (\failure -> guard (isDoesNotExistError failure || isPermissionError failure)) (signalProcessGroup signal group))

{- | Runs the command as a supervised child and gives its exit code and its whole standard output.
The output decodes as UTF-8 under any locale, and a byte that isn't UTF-8 becomes a lone surrogate, as in a path that @main@ decodes.
Its standard input and standard error are @\/dev\/null@.
A thread reads the output while the supervisor waits, so a child that writes much never blocks on a full pipe.
After the child's end the supervisor polls for the whole output, since a process outside the child's group may still hold it.
The record and any other exception end the read as 'stopReading' says.
-}
capturedText :: Supervisor -> Ending -> CreateProcess -> IO (ExitCode, String)
capturedText = capturedBeside Nothing

{- | Runs the command as 'capturedText' does, with a pipe as its standard error.
A thread keeps the end of what the command writes there, so a command that writes much never blocks on a full pipe.
The thread masks each read with its bookkeeping, so the bytes of a read that its end interrupts still count.
When the command ends with a status other than 0, the supervisor adds what the pipe still holds and writes that end to infector's standard error, cut as @relayedError@ says.
It never waits for a process that still holds the pipe, and it drops the text when standard error can't take it.
Those last reads end at the first one that gives nothing, and a second on the supervisor's clock after their start while a process keeps the pipe filled.
A command that ends with 0 adds nothing.
-}
diagnosedText :: Supervisor -> Ending -> CreateProcess -> IO (ExitCode, String)
diagnosedText supervisor ending command =
    bracket createPipe (\(readEnd, writeEnd) -> hClose writeEnd >> hClose readEnd) $ \(readEnd, writeEnd) -> do
        kept <- newIORef ByteString.empty
        let keepFrom :: IO Bool -> IO ByteString -> IO ()
            keepFrom goesOn next = do
                ended <- mask_ (next >>= \chunk -> ByteString.null chunk <$ modifyIORef' kept (ByteString.takeEnd (relayedErrorLimit + 1) . (<> chunk)))
                unless ended (goesOn >>= (`when` keepFrom goesOn next))
        reader <- forkIO (void (try @IOException (keepFrom (pure True) (ByteString.hGetSome readEnd 32768))))
        result@(code, _) <- capturedBeside (Just writeEnd) supervisor ending command `finally` killThread reader
        when (code /= ExitSuccess) $ do
            MonotonicTime start <- supervisorClock supervisor
            let withinWindow :: IO Bool
                withinWindow = (\(MonotonicTime now) -> now < start + lastReadsWindow) <$> supervisorClock supervisor
            void (try @IOException (keepFrom withinWindow (ByteString.hGetNonBlocking readEnd 32768)))
            end <- relayedError <$> readIORef kept
            void (try @IOException (ByteString.hPut stderr end >> hFlush stderr))
        pure result

-- | The nanoseconds that the reads of a failed command's standard error get after the command's end.
lastReadsWindow :: Word64
lastReadsWindow = 1000000000

-- | Runs the command as 'capturedText' says, with this handle as its standard error instead when there is one.
capturedBeside :: Maybe Handle -> Supervisor -> Ending -> CreateProcess -> IO (ExitCode, String)
capturedBeside errors supervisor ending command = do
    encoding <- mkTextEncoding "UTF-8//ROUNDTRIP"
    withOutput supervisor ending command errors $ \output child -> do
        hSetEncoding output encoding
        text <- newEmptyMVar
        reader <- forkIO (try @IOException (hGetContents output >>= \whole -> whole <$ evaluate (length whole)) >>= putMVar text)
        flip onException (stopReading reader output) $ do
            code <- awaitChild supervisor child
            (code,) <$> (pollUntil supervisor (tryTakeMVar text) >>= either throwIO pure)

{- | Ends the thread that reads the output and then closes infector's end of the output.
A process outside the child's group that holds the output then can't hold infector, and its next write fails.
A failure to close never replaces the exception that ended the wait.
-}
stopReading :: ThreadId -> Handle -> IO ()
stopReading reader output = killThread reader >> void (try @IOException (hClose output))

{- | Starts the command as a supervised child with @\/dev\/null@ as its standard input and a pipe as its standard output, which the action gets.
Its standard error is this handle, or @\/dev\/null@ without one.
-}
withOutput :: Supervisor -> Ending -> CreateProcess -> Maybe Handle -> (Handle -> Child -> IO r) -> IO r
withOutput supervisor ending command errors action =
    withBinaryFile "/dev/null" ReadWriteMode $ \empty -> do
        (output, child) <- startChild supervisor ending command{std_in = UseHandle empty, std_out = CreatePipe, std_err = UseHandle (fromMaybe empty errors)}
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
    Quit -> sigQUIT
    Terminate -> sigTERM

{- | Installs a handler for each interrupting signal, which records the first signal.
In front of GHC's runtime, each handler also notes the first signal that reached it, which 'endWith' reads.
A signal less than a second after the first changes nothing, as 'recordDelivery' says.
A later signal ends the group of every child that runs and then ends the process by that signal at once, or with 128 plus its number for process 1.
@SIGHUP@ and @SIGTERM@ stay ignored when the process started with them ignored, as under @nohup@.
GHC's runtime has already replaced the dispositions of @SIGINT@ and @SIGQUIT@ that the process started with, so both always get the handler.
The check of an inherited disposition ignores the signal until the handler takes its place, so the check loses a signal that arrives in that instant.
-}
installInterruptHandlers :: Supervisor -> IO ()
installInterruptHandlers supervisor = forUnignoredInterruptions $ \signal -> do
    void (installHandler (platformSignal signal) (Catch (onSignal signal)) Nothing)
    throwErrnoIfMinus1_ "sigaction" (noteArrivals (platformSignal signal))
  where
    onSignal :: InterruptingSignal -> IO ()
    onSignal signal = recordSignal supervisor signal >>= traverse_ endAtOnce

    endAtOnce :: InterruptingSignal -> IO ()
    endAtOnce signal = do
        place <- currentPlace
        -- The handler runs in a thread of its own, where 'exitWith' would end only that thread.
        case processEnd place Nothing (Interrupted signal) of
            ExitWithStatus code -> exitImmediately (ExitFailure code)
            EndBySignal ending -> endBySignal ending

{- | Runs the action for each interrupting signal, except @SIGHUP@ and @SIGTERM@ when the process started with them ignored, as 'installInterruptHandlers' says.
The check of an ignored signal leaves the signal ignored.
-}
forUnignoredInterruptions :: (InterruptingSignal -> IO ()) -> IO ()
forUnignoredInterruptions action = for_ [minBound .. maxBound] $ \signal -> do
    kept <- case signal of
        Interrupt -> pure False
        Quit -> pure False
        _ -> (== ignoredDisposition) <$> setDisposition (platformSignal signal) ignoredDisposition
    unless kept (action signal)

foreign import capi unsafe "signal.h value SIG_IGN" ignoredDisposition :: FunPtr (CInt -> IO ())

foreign import capi unsafe "signal.h signal" setDisposition :: CInt -> FunPtr (CInt -> IO ()) -> IO (FunPtr (CInt -> IO ()))

{- | Gives @SIGCHLD@ its default action, which the process may have inherited as ignored.
On Linux an ignored @SIGCHLD@ survives the exec, and the kernel then reaps every child at once, so no wait could learn how a child ended.
It runs before the process starts any child.
-}
resetChildSignal :: IO ()
resetChildSignal = void (installHandler sigCHLD Default Nothing)

{- | The guard for private arguments from 'startGuarded' with an @AF_UNIX@ stream socket on standard input, and nothing otherwise.
The guard ends the process itself and never writes to its standard output or its standard error.

It gives @SIGCHLD@ its default action, and an interrupting signal changes nothing for it, so only the campaign and the socket end the command.
It starts the command only after the campaign's request, and answers whether the command started or the errno of its failed start.
The command starts in a process group of its own, or in a session of its own when the arguments say so, with @\/dev\/null@ as its standard input.
It inherits the guard's environment, standard output, and standard error, and no other descriptor, the control socket included.

The guard then checks for the command's end without reaping it, first a tenth of a millisecond apart and then up to ten milliseconds apart.
Between checks, the guard sends the group @SIGTERM@ or @SIGKILL@ on request.
If the socket closes, the guard sends @SIGKILL@.
Once the command ended or the socket closed, the guard sends the group @SIGKILL@, which ends every member that the command left, and only then reaps the command.
It reports the command's exit code only after the command's own end.
Any failure of the guard ends the command's group too, and the guard ends without a report.
-}
commandGuard :: [String] -> IO (Maybe (IO ()))
commandGuard arguments = case guardedCommandOf arguments of
    Nothing -> pure Nothing
    Just command -> bool Nothing (Just (guardCommand command)) <$> isControlSocket controlEnd

-- | The guard's end of the control socket, its standard input.
controlEnd :: Fd
controlEnd = Fd 0

-- | Runs the guard of the command, as 'commandGuard' says, and ends the process.
guardCommand :: GuardedCommand -> IO ()
guardCommand command = handle (\(_ :: SomeException) -> exitImmediately (ExitFailure 1)) $ do
    resetChildSignal
    forUnignoredInterruptions (\signal -> void (installHandler (platformSignal signal) (Catch (pure ())) Nothing))
    setFdOption controlEnd NonBlockingRead False
    request <- receiveBytes controlEnd 1
    unless (request == startRequest) (exitImmediately (ExitFailure 1))
    started <- try @IOException $ withBinaryFile "/dev/null" ReadMode $ \empty ->
        createProcess
            (proc (guardedExecutable command) (guardedArguments command))
                { cwd = guardedDirectory command
                , std_in = UseHandle empty
                , close_fds = True
                , create_group = not (guardedSession command)
                , new_session = guardedSession command
                }
    case started of
        Left failure -> void (sendBytes controlEnd (failedStartReply (fromMaybe 0 (ioe_errno failure)))) >> exitImmediately ExitSuccess
        Right (_, _, _, process) -> getPid process >>= maybe (exitImmediately (ExitFailure 1)) (guardLeader process)

{- | Watches the started command, which leads its group, and ends the process after the command's reap, as 'commandGuard' says.
The group's ID stays reserved for every signal, since the guard reaps the command only after its last signal.
-}
guardLeader :: ProcessHandle -> ProcessID -> IO ()
guardLeader process group = do
    watched <- try @SomeException (sendBytes controlEnd startedReply >>= bool (pure False) (watch 100))
    void (try @SomeException (killGroup group))
    code <- try @SomeException (waitForProcess process)
    case (watched, code) of
        (Right True, Right exit) -> sendBytes controlEnd (exitReport exit) >> exitImmediately ExitSuccess
        _ -> exitImmediately (ExitFailure 1)
  where
    -- Answers whether the command ended, or 'False' once the socket closed.
    watch :: Int -> IO Bool
    watch pause = do
        ended <- leaderEnded group
        if ended
            then pure True
            else do
                ready <- timeout pause (threadWaitRead controlEnd)
                case ready of
                    Nothing -> watch (min 10000 (2 * pause))
                    Just () -> receiveBytes controlEnd 1 >>= requested

    requested :: ByteString -> IO Bool
    requested request
        | request == terminateRequest = signalGroup sigTERM group >> watch 100
        | request == killRequest = killGroup group >> watch 100
        | otherwise = pure False

{- | Ends the process with the status, or by the signal that the record holds, as 'processEnd' decides.
A signal recorded after the campaign's last wait thus ends the process after the lines and the reports of the campaign's own status.
A signal that reached the process before its handler ran counts as recorded, as 'firstArrival' notes it.
The calling thread raises the signal under its default disposition.
-}
endWith :: Supervisor -> ExitStatus -> IO a
endWith supervisor status = do
    recorded <- readIORef (supervisorRecord supervisor)
    arrived <- firstArrival
    place <- currentPlace
    case processEnd place ((recordedSignal <$> recorded) <|> arrived) status of
        ExitWithStatus 0 -> exitSuccess
        ExitWithStatus code -> exitWith (ExitFailure code)
        EndBySignal signal -> endBySignal signal

-- | The place of this process in its PID namespace.
currentPlace :: IO ProcessPlace
currentPlace = processPlace . fromIntegral <$> getProcessID

{- | The first interrupting signal that reached a handler that 'installInterruptHandlers' installed, as the handler noted it before GHC's runtime took the signal.
GHC's runtime runs the Haskell handler in a thread of its own once a capability is free.
The note can thus hold a signal whose Haskell handler hasn't run yet.
-}
firstArrival :: IO (Maybe InterruptingSignal)
firstArrival = (\number -> find ((== number) . platformSignal) [minBound .. maxBound]) <$> noteOfFirstArrival

foreign import ccall unsafe "infector_note_arrivals" noteArrivals :: CInt -> IO CInt

foreign import ccall unsafe "infector_first_arrival" noteOfFirstArrival :: IO CInt

{- | Raise the signal in the calling thread.
On macOS the runtime's signal to the whole process can lose the race to its fallback exit with status 255.
-}
endBySignal :: InterruptingSignal -> IO a
endBySignal signal = raiseDefault (platformSignal signal) >> exitImmediately (ExitFailure 255)

foreign import ccall unsafe "infector_raise_default" raiseDefault :: CInt -> IO ()
