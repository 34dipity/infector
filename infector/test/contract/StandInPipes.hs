{- | The named pipes of a stand-in that blocks until the test releases it.
They tell the test without a clock when the stand-in started and when every process of its group ended.
The stand-in and two children of its own hold the liveness pipe for writing.
The first child reads the release pipe until its end, and the second child reads the first one's output until its end.
The stand-in writes a start line into the start pipe and then waits for the second child.
Only the first child reads the release pipe, since a second reader of a named pipe on macOS once stayed blocked after the pipe's end.
The test holds the start and release pipes open for reading and writing and the liveness pipe open for reading.
Its release closes its end of the release pipe, and the end of the action releases every stand-in that still waits.
The test's ends close on exec, so no child inherits them.

A blocking read in a thread of its own waits for the liveness pipe's end.
The runtime's event queue reports no end of a named pipe on macOS.
-}
module StandInPipes (
    StandInPipes (..),
    withStandInPipes,
    startChildren,
    blockingLines,
    outlivingLines,
    holdingLines,
    notedWithin,
    startedWithin,
    endedWithin,
    patience,
    within,
    awaited,
    awaitedFor,
    quoted,
) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (modifyMVar_, newEmptyMVar, newMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, finally, try)
import Control.Monad (when)
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Foreign.Marshal.Alloc (allocaBytes)
import System.Directory (doesFileExist, removeFile)
import System.FilePath ((</>))
import System.IO (Handle, hClose, hGetLine)
import System.Posix.Files (createNamedPipe)
import System.Posix.IO (FdOption (NonBlockingRead), OpenFileFlags (cloexec, nonBlock), OpenMode (ReadOnly, ReadWrite), closeFd, defaultFileFlags, fdReadBuf, fdToHandle, openFd, setFdOption)
import System.Timeout (timeout)
import Test.Tasty.HUnit (assertFailure)

-- | The three named pipes of one stand-in, the test's end of the start pipe, and the release.
type StandInPipes :: Type
data StandInPipes = StandInPipes
    { pipesStart :: FilePath
    , pipesAlive :: FilePath
    , pipesRelease :: FilePath
    , pipesStartEnd :: Handle
    -- ^ The test's end of the start pipe, which gives the stand-in's start line.
    , pipesReleased :: IO ()
    -- ^ Releases the stand-in and its child, and does nothing after the first time.
    }

{- | Runs an action with the three named pipes of the stand-in with this key in this directory.
The pipes are @started-@, @alive-@, and @release-@ followed by the key, and they're gone after the action, so a later stand-in with the key doesn't block.
-}
withStandInPipes :: FilePath -> String -> (StandInPipes -> IO a) -> IO a
withStandInPipes directory key action = do
    let path :: String -> FilePath
        path name = directory </> name <> "-" <> key
        (started, alive, release) = (path "started", path "alive", path "release")
    traverse_ (`createNamedPipe` 0o600) [started, alive, release]
    releaseEnd <- openFd release ReadWrite defaultFileFlags{cloexec = True, nonBlock = True}
    open <- newMVar True
    let released = modifyMVar_ open (\stillOpen -> False <$ when stillOpen (closeFd releaseEnd))
    flip finally (released >> traverse_ removeFile [started, alive, release]) $
        bracket (openFd started ReadWrite defaultFileFlags{cloexec = True, nonBlock = True} >>= fdToHandle) hClose $ \startEnd ->
            bracket (openFd alive ReadOnly defaultFileFlags{cloexec = True, nonBlock = True}) (\aliveEnd -> released >> closeFd aliveEnd) $ \_ ->
                action (StandInPipes started alive release startEnd released)

{- | The lines of a stand-in that blocks, as the module's description says, with this start line.
It starts both children before its start line, so a release after that line reaches them.
After the release it closes both pipes and goes on.
-}
blockingLines :: String -> StandInPipes -> [String]
blockingLines line pipes = startChildren line pipes <> ["wait \"$!\"", "exec 3>&- 4<&-"]

-- | Starts both children in the stand-in's group and writes the start line without waiting for them.
startChildren :: String -> StandInPipes -> [String]
startChildren line pipes =
    [ "exec 3> " <> quoted (pipesAlive pipes) <> " 4< " <> quoted (pipesRelease pipes)
    , "read -r line <&4 | read -r line &"
    , "printf '%s\\n' " <> quoted line <> " > " <> quoted (pipesStart pipes)
    ]

{- | The lines of a stand-in that blocks as 'blockingLines' says, and whose group outlives @SIGTERM@, with this start line.
Its two children ignore @SIGTERM@, and the stand-in appends a line to the marker for each @SIGTERM@ and goes on waiting for them.
A wait that a trapped signal cut short gives a status greater than 128, so the stand-in waits again until the children end.
-}
outlivingLines :: FilePath -> String -> StandInPipes -> [String]
outlivingLines marker line pipes =
    [ "trap '' TERM"
    , "exec 3> " <> quoted (pipesAlive pipes) <> " 4< " <> quoted (pipesRelease pipes)
    , "read -r line <&4 | read -r line &"
    , "trap " <> quoted ("printf '%s\\n' term >> " <> quoted marker) <> " TERM"
    , "printf '%s\\n' " <> quoted line <> " > " <> quoted (pipesStart pipes)
    , "wait \"$!\"; while [ \"$?\" -gt 128 ]; do wait \"$!\"; done"
    , "exec 3>&- 4<&-"
    ]

{- | The lines of a stand-in with this start line that leaves a child in a process group of its own.
The child holds the stand-in's standard output until the test releases it.
It moves to its own group through Perl's @setpgrp@, since the shell on Linux turns job control off without a terminal.
The child confirms the move through a pipe before the parent can exit and the guard can end the group.
The start line follows the move, so no signal to the stand-in's group reaches the child after that line.
After the release, the child writes a line to the output it holds and notes in the marker whether the write worked: @written@ or @refused@.
A stand-in that waits ends after the child, and any other ends after the move.
-}
holdingLines :: String -> FilePath -> Bool -> StandInPipes -> [String]
holdingLines line marker waits pipes =
    ["exec /usr/bin/perl -e " <> quoted holder <> " " <> unwords (map quoted arguments) <> " < " <> quoted (pipesRelease pipes)]
  where
    arguments :: [String]
    arguments = [line, pipesStart pipes, marker, if waits then "1" else "0"]

    holder :: String
    holder =
        unlines
            [ "my ($line, $start, $marker, $wait) = @ARGV;"
            , "pipe(my $ready, my $moved) or die;"
            , "my $child = fork; die unless defined $child;"
            , "if ($child) { close $moved; <$ready> or die; waitpid($child, 0) if $wait; exit 0; }"
            , "close $ready; setpgrp(0, 0) or die; print $moved \"ready\\n\"; close $moved;"
            , "open(my $s, '>', $start) or die; print $s \"$line\\n\"; close $s; <STDIN>;"
            , "$SIG{PIPE} = 'IGNORE'; my $written = print STDOUT \"late\\n\"; $written = close(STDOUT) && $written;"
            , "open(my $m, '>', $marker) or die; print $m ($written ? \"written\\n\" : \"refused\\n\"); close $m;"
            ]

{- | The lines of the file once it holds at least one, or nothing once the bound of 'within' passed.
No event announces the file's lines, so the wait polls the file a millisecond apart.
-}
notedWithin :: FilePath -> IO (Maybe [String])
notedWithin path = within poll
  where
    poll :: IO [String]
    poll = do
        present <- doesFileExist path
        noted <- if present then lines <$> readFile path else pure []
        if null noted then threadDelay 1000 >> poll else pure noted

-- | The stand-in's start line, or nothing once the bound of 'within' passed.
startedWithin :: StandInPipes -> IO (Maybe String)
startedWithin = within . hGetLine . pipesStartEnd

{- | Whether the liveness pipe reaches its end before the bound of 'within' passes, which happens once no process holds it for writing.
Only a stand-in that already wrote its start line holds the pipe, and before that the pipe ends at once.
The read opens a reading end of its own, which its thread closes after the read.
A group that outlives the test thus leaves the thread blocked, but never the close of the test's own end.
-}
endedWithin :: StandInPipes -> IO Bool
endedWithin pipes = do
    ended <- newEmptyMVar
    reading <- openFd (pipesAlive pipes) ReadOnly defaultFileFlags{cloexec = True, nonBlock = True}
    setFdOption reading NonBlockingRead False
    _ <- forkIO ((try @IOException (allocaBytes 1 (\buffer -> fdReadBuf reading buffer 1)) `finally` closeFd reading) >>= putMVar ended)
    (== Just (Right 0)) <$> within (takeMVar ended)

{- | The microseconds that a wait gives its event: two minutes.
The bound ends a case whose event never comes, and no case takes its verdict from the moment at which the bound passes.
Other work on the host delays a correct run by seconds, so the bound stays far from such a run.
-}
patience :: Int
patience = 120 * 1000000

-- | The value of an action that ends before 'patience' passed.
within :: IO a -> IO (Maybe a)
within = timeout patience

-- | The value of an action that ends before 'patience' passed, or a failure of the case that names the event.
awaited :: String -> IO a -> IO a
awaited = awaitedFor patience

-- | The value of an action that ends within this many microseconds, or a failure of the case that names the event.
awaitedFor :: Int -> String -> IO a -> IO a
awaitedFor bound event action = timeout bound action >>= maybe (assertFailure ("expected " <> event <> ", but the wait passed its bound")) pure

-- | A shell word that holds this text as it stands.
quoted :: String -> String
quoted text = "'" <> concatMap (\character -> if character == '\'' then "'\\''" else [character]) text <> "'"
