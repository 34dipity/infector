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

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar (modifyMVar_, newMVar)
import Control.Exception (IOException, bracket, finally, onException, try)
import Control.Monad (unless, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Foreign.C.Error (throwErrnoIfMinus1_)
import Foreign.C.Types (CInt (CInt), CULong (CULong))
import Foreign.Marshal.Alloc (alloca)
import Foreign.Ptr (Ptr, castPtr)
import Foreign.Storable (peek)
import ProcessLock (exclusively)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadMode, WriteMode), hClose, hSetBinaryMode, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Info (os)
import System.Posix.IO (FdOption (CloseOnExec, NonBlockingRead), closeFd, createPipe, dup, fdToHandle, fdWriteBuf, setFdOption)
import System.Posix.Process (getProcessGroupIDOf)
import System.Posix.Signals (Handler (Default, Ignore), installHandler, sigCHLD, sigHUP, sigKILL, sigTERM, signalProcess)
import System.Posix.Types (Fd (Fd), ProcessID)
import System.Process (
    CreateProcess (create_group, cwd, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    createProcess,
    getPid,
    proc,
    waitForProcess,
    withCreateProcess,
 )
import System.Timeout (timeout)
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
    -- ^ Fills the pipe of the process's standard error with the byte 1 until no write can add a byte, so the process's next write waits for a read.
    , interruptibleDrain :: IO ByteString
    -- ^ Closes the test's writing end of that pipe and reads the rest of the pipe to its end, without the bytes of the fill.
    , interruptibleEnded :: IO (Maybe ExitCode)
    {- ^ Waits for the process to end and gives its exit status, or nothing after ten seconds.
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
Its standard error is a pipe whose reading end and whose fill the action gets, and the bytes that the action gives become the run's standard error.
The test keeps a writing end of that pipe, so the action must drain the pipe to reach its end.
The process starts with the given dispositions of the hang-up and termination signals, which the suite's own process takes only for the start.
The action may signal the process and its group before it gives its bytes, and the run waits for the process only after that.
An exception of the action ends the process with @SIGKILL@ before it goes on.
-}
runExactlyInterruptible :: StartingSignals -> (Interruptible -> IO ByteString) -> FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runExactlyInterruptible signals action input executable directory arguments environment =
    exclusively . withSystemTempDirectory "infector-contract-streams" $ \streams -> do
        let outputPath = streams </> "stdout"
        (exitCode, bytes) <- withErrorPipe $ \errors readEnd writeEnd given ->
            withBinaryFile outputPath WriteMode $ \outputHandle ->
                withBinaryFile input ReadMode $ \inputHandle -> do
                    childError <- dup writeEnd >>= \descriptor -> setFdOption descriptor CloseOnExec True >> fdToHandle descriptor
                    (_, _, _, process) <-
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
                                    (fill readEnd writeEnd)
                                    (given >> ByteString.filter (/= 1) <$> ByteString.hGetContents errors)
                                    (timeout 10000000 (waitForProcess process))
                                )
                    bytes <- interrupted `onException` (signalProcess sigKILL leader >> waitForProcess process)
                    (,bytes) <$> waitForProcess process
        Run exitCode <$> ByteString.readFile outputPath <*> pure bytes

{- | Runs an action with a pipe for a process's standard error.
The action gets the reading end as a handle and as the handle's descriptor, the test's writing end, and the action that closes that writing end once.
Both ends close on exec, and both close after the action.
-}
withErrorPipe :: (Handle -> Fd -> Fd -> IO () -> IO a) -> IO a
withErrorPipe action = bracket open (\(errors, _, _, given) -> given >> hClose errors) (\(errors, readEnd, writeEnd, given) -> action errors readEnd writeEnd given)
  where
    open :: IO (Handle, Fd, Fd, IO ())
    open = do
        (readEnd, writeEnd) <- createPipe
        traverse_ (\descriptor -> setFdOption descriptor CloseOnExec True) [readEnd, writeEnd]
        errors <- fdToHandle readEnd
        hSetBinaryMode errors True
        stillOpen <- newMVar True
        pure (errors, readEnd, writeEnd, modifyMVar_ stillOpen (\isOpen -> False <$ when isOpen (closeFd writeEnd)))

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

{- | Fills the pipe through its writing end with the byte 1 until no further byte fits and no later write can grow the pipe.
The writes don't block while they fill, and the end blocks again afterward, so the process that shares the end waits in its next write.
A write that doesn't fit halves the size of the next one, down to a single byte.
On macOS a write that doesn't fit grows the pipe up to 64 KiB, but only while all pipes of the system take less than 16 MiB.
The fill thus goes on there until the pipe holds 64 KiB, a millisecond apart while the system refuses to grow the pipe, and fails the case after ten seconds.
A pipe on Linux keeps the capacity of its creation.
-}
fill :: Fd -> Fd -> IO ()
fill readEnd writeEnd = do
    setFdOption writeEnd NonBlockingRead True
    (timeout 10000000 untilFull >>= maybe (assertFailure "expected the pipe of standard error to grow to 64 KiB within ten seconds") pure)
        `finally` setFdOption writeEnd NonBlockingRead False
  where
    -- The largest pipe on macOS, four times its PIPE_SIZE, which the kernel's choose_pipespace never exceeds.
    largestPipe :: Int
    largestPipe = 65536

    chunk :: ByteString
    chunk = ByteString.replicate largestPipe 1

    untilFull :: IO ()
    untilFull = do
        go chunk
        queued <- bytesQueued readEnd
        when (os == "darwin" && queued < largestPipe) (threadDelay 1000 >> untilFull)

    go :: ByteString -> IO ()
    go bytes = unless (ByteString.null bytes) $ do
        written <- try @IOException (unsafeUseAsCStringLen bytes (\(pointer, size) -> fdWriteBuf writeEnd (castPtr pointer) (fromIntegral size)))
        go (either (const (ByteString.take (ByteString.length bytes `div` 2) bytes)) (const bytes) written)

-- | The bytes that wait in the pipe for a read, as @FIONREAD@ on its reading end gives them.
bytesQueued :: Fd -> IO Int
bytesQueued readEnd = alloca $ \count -> do
    throwErrnoIfMinus1_ "ioctl" (queuedBytes readEnd bytesToRead count)
    fromIntegral <$> peek count

foreign import capi unsafe "sys/ioctl.h ioctl" queuedBytes :: Fd -> CULong -> Ptr CInt -> IO CInt

foreign import capi unsafe "sys/ioctl.h value FIONREAD" bytesToRead :: CULong

-- | The exit status and both output streams of a run, which hold only what the synthetic environment gave the process.
describeRun :: Run -> String
describeRun run =
    unlines
        [ "exit status: " <> show (runExitCode run)
        , "standard output: " <> show (Text.unpack (decodeUtf8Lenient (runStandardOutput run)))
        , "standard error: " <> show (Text.unpack (decodeUtf8Lenient (runStandardError run)))
        ]
