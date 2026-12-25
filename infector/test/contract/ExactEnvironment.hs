{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE DerivingStrategies #-}

{- | The one way that the contract suite starts a process: with an environment that the test states in full.
The wrapper reads its whole environment, so nothing of the suite's own environment may reach it.
-}
module ExactEnvironment (
    Run (..),
    runExactly,
    runExactlyFrom,
    runExactlyIntoClosedPipe,
    runExactlyReadingError,
    Interruptible (..),
    StartingSignals (..),
    runExactlyInterruptible,
    describeRun,
) where

import Control.Concurrent.MVar (modifyMVar_, newMVar)
import Control.Exception (bracket, bracketOnError, bracket_, finally, onException)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Foreign.C.Error (Errno, eAGAIN, eINTR, eWOULDBLOCK, errnoToIOError, getErrno, throwErrnoIfMinus1_)
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (CInt), CSize (CSize))
import Foreign.Marshal.Array (allocaArray)
import Foreign.Ptr (Ptr)
import Foreign.Storable (peekElemOff)
import ProcessLock (exclusively)
import StandInPipes (within)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadMode, WriteMode), hClose, hSetBinaryMode, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.IO (FdOption (CloseOnExec, NonBlockingRead), closeFd, createPipe, dup, fdToHandle, setFdOption)
import System.Posix.Process (getProcessGroupIDOf)
import System.Posix.Signals (Handler (Default, Ignore), installHandler, sigCHLD, sigHUP, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (CSsize (CSsize), Fd (Fd), ProcessID)
import System.Process (
    CreateProcess (create_group, cwd, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    createProcess,
    getPid,
    proc,
    waitForProcess,
    withCreateProcess,
 )
import Test.Tasty.HUnit (assertFailure)

-- | A finished process and the exact bytes of its two output streams.
type Run :: Type
data Run = Run
    { runExitCode :: ExitCode
    , runStandardOutput :: ByteString
    , runStandardError :: ByteString
    }

{- | Runs an executable in a directory with arguments and exactly the given environment, and waits for it to exit.
The process gets the given list as its whole environment, so it inherits no variable of the suite.
Standard input is at its end, and both output streams go to files.
The run holds the process-wide lock, so no swap of the suite's own standard input happens while the process starts.
-}
runExactly :: FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactly = runFrom Nothing ToFile

{- | Runs an executable as 'runExactly' does, but with this regular file as its standard input.
A regular file never blocks a read, so a child that inherits the standard input and reads it gets the file's bytes at once.
-}
runExactlyFrom :: FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactlyFrom input = runFrom (Just input) ToFile

{- | Runs an executable as 'runExactlyFrom' does, but with a standard error that it can't write: a pipe whose reading end closed before the start.
The run's standard error is then empty.
The pipe's own descriptors close on exec, and the lock holds while the pipe exists, so no other child can inherit it.
-}
runExactlyIntoClosedPipe :: FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactlyIntoClosedPipe input = runFrom (Just input) ToClosedPipe

{- | Runs an executable as 'runExactlyFrom' does, but with a standard error that this action reads from a pipe while the process runs.
The action gets the pipe's reading end, must read it to its end, and gives the bytes that it read, which become the run's standard error.
The action reads the pipe before the run waits for the process, so it gets each byte that the process writes while the process still runs.
-}
runExactlyReadingError :: (Handle -> IO ByteString) -> FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactlyReadingError reader input = runFrom (Just input) (ToReader reader)

-- | Where the standard error of a run goes.
type ErrorStream :: Type
data ErrorStream
    = -- | A file of the run's own, whose bytes the run gives after the process ended.
      ToFile
    | -- | A pipe whose reading end closed before the start, so the run gives no bytes.
      ToClosedPipe
    | -- | A pipe that this action reads while the process runs, which gives the bytes that it read.
      ToReader (Handle -> IO ByteString)

{- | Runs an executable with exactly the given environment and the standard input that the first argument names, or one at its end.
Its standard error goes where the second argument says.
-}
runFrom :: Maybe FilePath -> ErrorStream -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runFrom input stream executable directory arguments environment =
    exclusively . withSystemTempDirectory "infector-contract-streams" $ \streams -> do
        let outputPath = streams </> "stdout"
            errorPath = streams </> "stderr"
        (exitCode, readErrors) <-
            withBinaryFile outputPath WriteMode $ \outputHandle ->
                withError errorPath $ \errorStream ->
                    withInput $ \inputStream ->
                        withCreateProcess
                            (proc executable arguments)
                                { cwd = Just directory
                                , env = Just environment
                                , std_in = inputStream
                                , std_out = UseHandle outputHandle
                                , std_err = errorStream
                                }
                            ( \created _ readable process -> do
                                traverse_ hClose created
                                bytes <- case (stream, readable) of
                                    (ToReader reader, Just handle) -> hSetBinaryMode handle True >> reader handle
                                    _ -> pure ByteString.empty
                                (,bytes) <$> waitForProcess process
                            )
        Run exitCode <$> ByteString.readFile outputPath <*> case stream of
            ToFile -> ByteString.readFile errorPath
            ToClosedPipe -> pure ByteString.empty
            ToReader _ -> pure readErrors
  where
    withInput :: (StdStream -> IO a) -> IO a
    withInput action = case input of
        Nothing -> action CreatePipe
        Just path -> withBinaryFile path ReadMode (action . UseHandle)

    withError :: FilePath -> (StdStream -> IO a) -> IO a
    withError errorPath action = case stream of
        ToFile -> withBinaryFile errorPath WriteMode (action . UseHandle)
        ToReader _ -> action CreatePipe
        ToClosedPipe ->
            bracket createPipe (\(_, writeEnd) -> closeFd writeEnd) $ \(readEnd, writeEnd) -> do
                traverse_ (\descriptor -> setFdOption descriptor CloseOnExec True) [readEnd, writeEnd]
                closeFd readEnd
                duplicate <- dup writeEnd
                setFdOption duplicate CloseOnExec True
                bracket (fdToHandle duplicate) hClose (action . UseHandle)

-- | What a test gets of a process that it may interrupt.
type Interruptible :: Type
data Interruptible = Interruptible
    { interruptibleProcess :: ProcessID
    -- ^ The process's id, which also names the process group that the process leads, and which no other process can take before a wait for the process.
    , interruptibleError :: Handle
    -- ^ The reading end of the process's standard error.
    , interruptibleFill :: IO ()
    -- ^ Fills the socket with the byte 1 so the next write to standard error waits for a read.
    , interruptibleDrain :: IO ByteString
    -- ^ Closes the test's writing end and reads standard error to its end, dropping the fill bytes.
    , interruptibleEnded :: IO (Maybe ExitCode)
    {- ^ Waits for the process to end and gives its exit status, or nothing once the bound of 'within' passed.
    The run's own wait then gives the same status, and the action signals the ended process no more, since its id may name another process.
    -}
    }

-- | The dispositions of the hang-up, termination, and child signals that a process starts with.
type StartingSignals :: Type
data StartingSignals
    = -- | Each starts with its default action.
      DefaultSignals
    | -- | The hang-up signal starts ignored, as under @nohup@, and the others with their default action.
      IgnoredHangup
    | -- | The termination signal starts ignored, and the others with their default action.
      IgnoredTermination
    | -- | The child signal starts ignored, so the kernel reaps the process's children on its own, and the others start with their default action.
      IgnoredChildSignal
    deriving stock (Eq)

{- | Runs an executable as 'runExactlyFrom' does, as the leader of a process group of its own, while this action may interrupt it.
The action can fill the socket that carries standard error while the process runs.
It must drain the socket to close the test's writing end and return the bytes of standard error.
The process starts with the given dispositions of the hang-up and termination signals, which the suite's own process takes only for the start.
The action may signal the process and its group before it gives its bytes, and the run waits for the process only after that.
An exception of the action ends the process with @SIGKILL@ before it goes on.
-}
runExactlyInterruptible :: StartingSignals -> (Interruptible -> IO ByteString) -> FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactlyInterruptible signals action input executable directory arguments environment =
    exclusively . withSystemTempDirectory "infector-contract-streams" $ \streams -> do
        let outputPath = streams </> "stdout"
        (exitCode, bytes) <- withErrorSocket $ \errors writeEnd given ->
            withBinaryFile outputPath WriteMode $ \outputHandle ->
                withBinaryFile input ReadMode $ \inputHandle -> do
                    (_, _, _, process) <-
                        bracketOnError (dup writeEnd >>= ownedHandle) hClose $ \childError ->
                            withStartingSignals signals $
                                createProcess
                                    (proc executable arguments)
                                        { cwd = Just directory
                                        , env = Just environment
                                        , std_in = UseHandle inputHandle
                                        , std_out = UseHandle outputHandle
                                        , std_err = UseHandle childError
                                        , create_group = True
                                        }
                    leader <- getPid process >>= maybe (assertFailure "the started process has no id") pure
                    let interrupted = do
                            group <- getProcessGroupIDOf leader
                            unless (leader > 1 && group == leader) (assertFailure "the started process must lead a process group of its own")
                            action
                                ( Interruptible
                                    leader
                                    errors
                                    (fill writeEnd)
                                    (given >> ByteString.filter (/= 1) <$> ByteString.hGetContents errors)
                                    (within (waitForProcess process))
                                )
                    bytes <- interrupted `onException` (signalProcess sigKILL leader >> waitForProcess process)
                    (,bytes) <$> waitForProcess process
        Run exitCode <$> ByteString.readFile outputPath <*> pure bytes

{- | Runs an action with an @AF_UNIX@ stream socket pair for a process's standard error.
The action gets the reading end as a handle, the test's writing end, and the action that closes that writing end once.
Both ends close on exec and after the action, even if setup fails.
-}
withErrorSocket :: (Handle -> Fd -> IO () -> IO a) -> IO a
withErrorSocket action = bracket open (\(errors, _, given) -> given `finally` hClose errors) (\(errors, writeEnd, given) -> action errors writeEnd given)
  where
    open :: IO (Handle, Fd, IO ())
    open = do
        (readEnd, writeEnd) <- connectedSockets
        errors <- ownedHandle readEnd `onException` closeFd writeEnd
        stillOpen <-
            (setFdOption writeEnd CloseOnExec True >> hSetBinaryMode errors True >> newMVar True)
                `onException` (hClose errors `finally` closeFd writeEnd)
        pure (errors, writeEnd, modifyMVar_ stillOpen (\isOpen -> False <$ when isOpen (closeFd writeEnd)))

-- | The reading and writing ends of an @AF_UNIX@ stream socket pair.
connectedSockets :: IO (Fd, Fd)
connectedSockets = allocaArray 2 $ \descriptors -> do
    throwErrnoIfMinus1_ "socketpair" (socketPair unixDomain streamSocket 0 descriptors)
    readEnd <- peekElemOff descriptors 0
    writeEnd <- peekElemOff descriptors 1
    pure (Fd readEnd, Fd writeEnd)

foreign import capi unsafe "sys/socket.h socketpair" socketPair :: CInt -> CInt -> CInt -> Ptr CInt -> IO CInt

foreign import capi unsafe "sys/socket.h value AF_UNIX" unixDomain :: CInt

foreign import capi unsafe "sys/socket.h value SOCK_STREAM" streamSocket :: CInt

{- | A handle that owns the descriptor, which closes on exec.
The descriptor closes when a step before the handle fails.
-}
ownedHandle :: Fd -> IO Handle
ownedHandle descriptor = (setFdOption descriptor CloseOnExec True >> fdToHandle descriptor) `onException` closeFd descriptor

{- | Runs the start of a process with these dispositions of the hang-up, termination, and child signals, and restores the suite's own afterward.
The suite's own child signal changes only for a start with it ignored, and the lock that every start holds keeps another child from ending in that instant.
-}
withStartingSignals :: StartingSignals -> IO a -> IO a
withStartingSignals signals start = bracket (traverse swap dispositions) (traverse_ swap) (const start)
  where
    dispositions =
        [(sigHUP, if signals == IgnoredHangup then Ignore else Default), (sigTERM, if signals == IgnoredTermination then Ignore else Default)]
            <> [(sigCHLD, Ignore) | signals == IgnoredChildSignal]
    swap (signal, handler) = (,) signal <$> installHandler signal handler Nothing

{- | Fill the socket until even a single byte would block.
Only a write that would block halves the chunk size.
The child shares the writing end, so restore blocking mode before the child writes again.
-}
fill :: Fd -> IO ()
fill writeEnd =
    bracket_ (setFdOption writeEnd NonBlockingRead True) (setFdOption writeEnd NonBlockingRead False) $
        unsafeUseAsCStringLen (ByteString.replicate 16384 1) (uncurry go)
  where
    go :: CString -> Int -> IO ()
    go bytes size = do
        written <- writeBytes writeEnd bytes (fromIntegral size)
        errno <- getErrno
        case compare written 0 of
            GT -> go bytes size
            EQ -> assertFailure "expected each write of the fill to add a byte or to block"
            LT
                | errno == eINTR -> go bytes size
                | wouldBlock errno -> when (size > 1) (go bytes (size `div` 2))
                | otherwise -> ioError (errnoToIOError "write" errno Nothing Nothing)

    wouldBlock :: Errno -> Bool
    wouldBlock errno = errno == eAGAIN || errno == eWOULDBLOCK

foreign import capi unsafe "unistd.h write" writeBytes :: Fd -> CString -> CSize -> IO CSsize

-- | The exit status and both output streams of a run, which hold only what the synthetic environment gave the process.
describeRun :: Run -> String
describeRun run =
    unlines
        [ "exit status: " <> show (runExitCode run)
        , "standard output: " <> show (Text.unpack (decodeUtf8Lenient (runStandardOutput run)))
        , "standard error: " <> show (Text.unpack (decodeUtf8Lenient (runStandardError run)))
        ]
