{-# LANGUAGE OverloadedStrings #-}

{- | The only ways that the contract suite starts @infector run@ as a whole executable.
One helper runs it plainly, a sibling gives it a broken standard error, and a third gives it a standard error that the test reads while infector runs.
A fourth starts it as the leader of a process group of its own, which the test may signal while it reads that standard error.
The program derives every path that it writes from its working directory, so a wrong working directory could reach outside the test's own tree.
Each helper refuses a working directory that sits less than two levels below the per-test root.
It checks the path as given and again after its links.
All four helpers make the same check, and the process gets exactly the stated environment, holds the process-wide lock, and has a deadline.
Its standard input is a regular file of the per-test root with a known line, so a cabal that inherited it would read a byte at once.
The helpers start infector with the default disposition of the broken-pipe signal, and the whole runs rely on that.
Their stand-ins check that disposition by behaviour, since infector passes the disposition that it started with on to every child.
-}
module InfectorRun (
    runInfector,
    runInfectorWithBrokenError,
    runInfectorReadingError,
    runInfectorInterruptible,
    deepEnough,
) where

import Control.Monad (unless)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (stripPrefix)
import ExactEnvironment (Interruptible, Run, StartingSignals, runExactlyFrom, runExactlyInterruptible, runExactlyIntoClosedPipe, runExactlyReadingError)
import StandInPipes (patience)
import System.Directory (canonicalizePath)
import System.FilePath ((</>))
import System.IO (Handle)
import System.Timeout (timeout)
import Test.Tasty.HUnit (assertFailure)

{- | Runs @infector@ at this path in this working directory with these arguments and exactly this environment.
The working directory must sit at least two levels below the per-test root, and so must its canonical path.
A run that passes its deadline of ten minutes fails the test, and the deadline ends the process.
The deadline spans five waits of 'patience', so a wait inside a run ends first and names its event.
-}
runInfector :: FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runInfector = checkedRun runExactlyFrom

{- | Runs @infector@ as 'runInfector' does, with the same checks, the same environment, the lock, and the deadline.
Its standard error is a pipe whose reading end closed before the start, so no write to it can succeed, and the run's standard error is empty.
Cabal shares that standard error, so a run that reaches cabal needs a cabal that writes nothing, since a write would end cabal by the broken-pipe signal.
-}
runInfectorWithBrokenError :: FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runInfectorWithBrokenError = checkedRun runExactlyIntoClosedPipe

{- | Runs @infector@ as 'runInfector' does, with the same checks, the same environment, the lock, and the deadline.
Its standard error is a pipe that this action reads while infector runs, and the run's standard error holds the bytes that the action gives.
-}
runInfectorReadingError :: (Handle -> IO ByteString) -> FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runInfectorReadingError reader = checkedRun (runExactlyReadingError reader)

{- | Runs @infector@ as 'runInfector' does, with the same checks, the same environment, the lock, and the deadline, as the leader of a process group of its own.
It starts with these dispositions of the hang-up and termination signals, and the action may signal it and its group while it runs.
The action gets the process id and drains the socket that carries standard error.
-}
runInfectorInterruptible :: StartingSignals -> (Interruptible -> IO ByteString) -> FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
runInfectorInterruptible signals action = checkedRun (runExactlyInterruptible signals action)

-- | Runs @infector@ through this way of starting it, after the check of the working directory's depth and with the input file and the deadline.
checkedRun :: (FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run) -> FilePath -> FilePath -> FilePath -> [String] -> [(String, String)] -> IO Run
checkedRun start infector root workingDirectory arguments environment = do
    canonical <- canonicalizePath workingDirectory
    unless (deepEnough root workingDirectory && deepEnough root canonical) $
        assertFailure "the working directory of infector run must sit at least two levels below the per-test root"
    let input = root </> "standard-input"
    ByteString.writeFile input "infector's own standard input\n"
    timeout (5 * patience) (start input infector workingDirectory arguments environment)
        >>= maybe (assertFailure "infector run passed its deadline of ten minutes") pure

{- | Whether a path sits at least two levels below a root, both absolute and spelled without @.@, @..@, or empty segments.
A path outside the root, a path one level below it, and a path with such a segment all fail the check.
-}
deepEnough :: FilePath -> FilePath -> Bool
deepEnough root path = case stripPrefix (root <> "/") path of
    Nothing -> False
    Just below -> length (segments below) >= 2 && all (`notElem` ["", ".", ".."]) (segments below) && take 1 root == "/"
  where
    segments :: FilePath -> [FilePath]
    segments remaining = case break (== '/') remaining of
        (segment, []) -> [segment]
        (segment, _ : rest) -> segment : segments rest
