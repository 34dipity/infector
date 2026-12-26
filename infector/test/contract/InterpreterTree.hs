{-# LANGUAGE OverloadedStrings #-}

{- | The fresh trees and the checks that the contract tests of the campaign interpreter share.
Each test works in a fresh root from the system, and every path that a request names sits at least two levels below that root.
A wrong removal or write thus stays inside the test's own root.
The tests perform only requests that read or change that tree, requests that run a suite, and the requests for Git on a repository in that tree.
They never perform a request for the environment, the working directory, the executable's path, or cabal.
The cases follow the branches of the model world's answers, so the interpreter answers as the world does wherever both can.
-}
module InterpreterTree (
    withBase,
    answer,
    answered,
    abortsWithItsLine,
    superuser,
    withMode,
    namesIn,
    runNamed,
    exactBytes,
    expectedBytes,
    expectedMode,
) where

import Control.Exception (IOException, finally, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Adapter.CampaignInterpreter (perform)
import Infector.Core.CampaignProgram (Step, abortLine)
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.Interruption (Waited, waited)
import Infector.Protocol.Digest (parseDigest, renderDigest)
import System.Directory (canonicalizePath, createDirectoryIfMissing, listDirectory)
import System.FilePath (takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (fileMode, getFileStatus, setFileMode)
import System.Posix.Types (FileMode)
import System.Posix.User (getEffectiveUserID)
import Test.Tasty.HUnit (Assertion, assertFailure, (@?=))

{- | Runs an action with the base directory of a fresh tree, two levels below a fresh temporary root.
The root takes its physical spelling, so a canonical path below it equals the path that the test builds.
-}
withBase :: (FilePath -> IO a) -> IO a
withBase action =
    withSystemTempDirectory "infector-interpreter" $ \temporary -> do
        root <- canonicalizePath temporary
        let base = root </> "a" </> "b"
        createDirectoryIfMissing True base
        action base

-- | The answer to a request, which must be an answer and not a fixed line.
answer :: Step a -> IO a
answer step = perform step >>= either (\line -> assertFailure ("expected an answer, but the interpreter gave the line " <> show line)) pure

-- | The answer of a wait, which must be the request's own answer and not an interruption.
answered :: Waited a -> IO a
answered = waited (\signal -> assertFailure ("expected an answer, but the wait was interrupted by " <> show signal)) pure

-- | Expects the request to end with exactly its fixed line.
abortsWithItsLine :: Step a -> Assertion
abortsWithItsLine step = do
    result <- perform step
    either (@?= abortLine step) (const (assertFailure ("expected the line " <> show (abortLine step) <> ", but the interpreter answered"))) result

-- | Whether the test runs as the superuser, for whom a missing read permission doesn't stop a read.
superuser :: IO Bool
superuser = (== 0) <$> getEffectiveUserID

-- | Runs an action and restores the path's permission bits afterward, so the removal of the temporary root can descend into it.
withMode :: FilePath -> FileMode -> IO a -> IO a
withMode path mode action = do
    original <- fileMode <$> getFileStatus path
    setFileMode path mode
    action `finally` setFileMode path original

-- | The names in a directory in ascending order.
namesIn :: FilePath -> IO [FilePath]
namesIn directory = sort <$> listDirectory directory

-- | The run id of these 16 lowercase hexadecimal digits, and its name.
runNamed :: Text -> IO (RunId, FilePath)
runNamed digits = either (\rejection -> assertFailure ("expected a digest, but got " <> show rejection)) (\digest -> pure (RunId digest, Text.unpack (renderDigest digest))) (parseDigest digits)

{- | The bytes of a file that the case expects after the request.
A file that the case can't read fails the case as an assertion that names the file, never as an exception of the test's own read.
-}
expectedBytes :: FilePath -> IO ByteString
expectedBytes path = try (ByteString.readFile path) >>= either (\(_ :: IOException) -> assertFailure ("expected a readable file " <> takeFileName path)) pure

-- | The permission bits of a file that the case expects after the request, where a missing file fails the case as an assertion that names it.
expectedMode :: FilePath -> IO FileMode
expectedMode path = try (getFileStatus path) >>= either (\(_ :: IOException) -> assertFailure ("expected a file " <> takeFileName path)) (pure . (`mod` 0o1000) . fileMode)

-- | Every byte value, a carriage return before a line feed, and no final line feed.
exactBytes :: ByteString
exactBytes = ByteString.pack [0 .. 255] <> "\r\nlast"
