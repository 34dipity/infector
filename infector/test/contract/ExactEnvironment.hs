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
    describeRun,
) where

import Control.Exception (bracket)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import ProcessLock (exclusively)
import System.Exit (ExitCode)
import System.FilePath ((</>))
import System.IO (Handle, IOMode (ReadMode, WriteMode), hClose, hSetBinaryMode, withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.IO (FdOption (CloseOnExec), closeFd, createPipe, dup, fdToHandle, setFdOption)
import System.Process (
    CreateProcess (cwd, env, std_err, std_in, std_out),
    StdStream (CreatePipe, UseHandle),
    proc,
    waitForProcess,
    withCreateProcess,
 )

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

-- | The exit status and both output streams of a run, which hold only what the synthetic environment gave the process.
describeRun :: Run -> String
describeRun run =
    unlines
        [ "exit status: " <> show (runExitCode run)
        , "standard output: " <> show (Text.unpack (decodeUtf8Lenient (runStandardOutput run)))
        , "standard error: " <> show (Text.unpack (decodeUtf8Lenient (runStandardError run)))
        ]
