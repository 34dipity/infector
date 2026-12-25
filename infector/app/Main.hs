{- | The CLI runs a campaign, wraps a test for Cabal, or guards one command.
The core supplies every output line and status of a campaign.
-}
module Main (main) where

import Control.Exception (IOException, SomeAsyncException, SomeException, fromException, handle, throwIO, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Maybe (isJust)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding, setForeignEncoding)
import Infector.Adapter.CampaignInterpreter (interpretProjectWithin)
import Infector.Adapter.CaptureWrapper (captureSuite)
import Infector.Adapter.Supervisor (commandGuard, endWith, installInterruptHandlers, newGuardedSupervisor, resetChildSignal)
import Infector.Core.CaptureWrapper (captureDirectoryOf)
import Infector.Core.CommandLine (requestsVersion, versionLine)
import Infector.Core.Interruption (Waited (Answered))
import Infector.Core.Pipeline (RunOutcome (HelpRequested), interpretedExit, outcomeAfterProjectLock, outputBytes, unexpectedFailureExit)
import Infector.Core.RunCampaign (runCampaign)
import System.Environment (getArgs, getEnvironment, getExecutablePath)
import System.Exit (exitWith)
import System.FilePath (searchPathSeparator)
import System.IO (Handle, hFlush, stderr, stdout)

{- | Sets the file-system and foreign encodings to UTF-8 with round trips before anything else.
The environment, the arguments, and paths then decode as UTF-8 under any locale, and a byte that isn't UTF-8 becomes a lone surrogate.
Messages go out as UTF-8 bytes, never through a handle's encoding.
A guard's private arguments with a control socket as standard input make the process a command's guard, as 'commandGuard' says.
That check comes first, since a guard of cabal's test runs gets @INFECTOR_CAPTURE_DIR@ in its environment.
Otherwise the environment, read once, decides the mode through 'captureDirectoryOf' before any argument counts.

Outside the wrapper's mode, @--version@ alone prints the core's version line on standard output and ends with the status 0.
For any other arguments, @SIGCHLD@ gets its default action, and the handlers of the interrupting signals record the first signal in a supervisor.
That supervisor starts each command through a guard of this process's own executable.
@runCampaign@ takes the arguments with the platform's search-path separator, and @interpretProjectWithin@ runs its program under that supervisor.
@outcomeAfterProjectLock@, @interpretedExit@, and @outputBytes@ give the status and the UTF-8 output.
A synchronous exception that escapes the interpreter ends the run through @unexpectedFailureExit@, and an asynchronous one goes on.
Requested help goes to standard output and campaign diagnostics go to standard error.
After the output, @endWith@ ends the process with the status, or by the signal that the supervisor recorded, as the core decides.
-}
main :: IO ()
main = do
    encoding <- mkTextEncoding "UTF-8//ROUNDTRIP"
    setFileSystemEncoding encoding
    setForeignEncoding encoding
    arguments <- getArgs
    guarding <- commandGuard arguments
    environment <- getEnvironment
    case (guarding, captureDirectoryOf environment) of
        (Just guarded, _) -> guarded
        (Nothing, Just directory) -> captureSuite directory environment >>= exitWith
        (Nothing, Nothing) | requestsVersion arguments -> deliver stdout (outputBytes [versionLine])
        (Nothing, Nothing) -> do
            resetChildSignal
            supervisor <- newGuardedSupervisor getExecutablePath
            installInterruptHandlers supervisor
            ending <- try @SomeException (interpretProjectWithin supervisor (runCampaign searchPathSeparator arguments))
            (outputLines, status) <- case ending of
                Right result -> pure (interpretedExit (outcomeAfterProjectLock <$> result))
                Left exception
                    | isAsynchronous exception -> throwIO exception
                    | otherwise -> pure unexpectedFailureExit
            let stream = case ending of
                    Right (Right (Answered HelpRequested)) -> stdout
                    _ -> stderr
            deliver stream (outputBytes outputLines)
            endWith supervisor status

{- | Write and flush the final output while preserving the exit status if the reader closes the pipe.
Infector never changes the disposition of the broken-pipe signal.
GHC's runtime already catches that signal, so a write into a pipe without a reader fails with an error, which the write drops.
-}
deliver :: Handle -> ByteString -> IO ()
deliver stream bytes = handle (\(_ :: IOException) -> pure ()) (ByteString.hPut stream bytes >> hFlush stream)

-- | Whether an exception is asynchronous, such as an interruption, which goes on instead of ending the run as an unexpected failure.
isAsynchronous :: SomeException -> Bool
isAsynchronous exception = isJust (fromException exception :: Maybe SomeAsyncException)
