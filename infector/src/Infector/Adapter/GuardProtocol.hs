{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The private protocol between a campaign and the guard of one of its commands.
The campaign starts the guard from its own executable with the guard's arguments, and the guard's standard input is one end of an @AF_UNIX@ stream socket pair.
Only the campaign holds the other end, so the end of the campaign closes the connection.

The campaign sends one byte that starts the command, and the guard answers whether the command started or the errno of its failed start.
Later, the campaign may ask the guard to send the command's group @SIGTERM@ or @SIGKILL@.
Once the command ended, the guard sends its exit code, where a signal that ended the command is the signal's number negated.
-}
module Infector.Adapter.GuardProtocol (
    GuardedCommand (..),
    guardArguments,
    guardedCommandOf,
    controlPair,
    closeQuietly,
    isControlSocket,
    sendBytes,
    receiveBytes,
    leaderEnded,
    startRequest,
    terminateRequest,
    killRequest,
    startedReply,
    failedStartReply,
    StartReply (..),
    readStartReply,
    exitReport,
    readExitReport,
) where

import Control.Exception (IOException, onException, try)
import Control.Monad (void)
import Data.Bits (shiftL, shiftR, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Foldable (traverse_)
import Data.Int (Int32)
import Data.Kind (Type)
import Data.Word (Word32)
import Foreign.C.Error (Errno (Errno), eINTR, getErrno, throwErrnoIfMinus1, throwErrnoIfMinus1_)
import Foreign.C.Types (CChar, CInt (CInt), CSize (CSize))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray)
import Foreign.Ptr (Ptr, castPtr, plusPtr)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.Posix.IO (FdOption (CloseOnExec), closeFd, fdReadBuf, setFdOption)
import System.Posix.Types (CPid (CPid), CSsize (CSsize), Fd (Fd), ProcessID)

-- | The command's session policy, working directory, executable, and literal arguments.
type GuardedCommand :: Type
data GuardedCommand = GuardedCommand
    { guardedSession :: Bool
    , guardedDirectory :: Maybe FilePath
    , guardedExecutable :: FilePath
    , guardedArguments :: [String]
    }

{- | The arguments of the guard of the command, which start with a private mark.
Every other argument stays literal, and no environment value is among them.
-}
guardArguments :: GuardedCommand -> [String]
guardArguments command =
    guardMark
        : (if guardedSession command then "session" else "group")
        : maybe "-" ('=' :) (guardedDirectory command)
        : guardedExecutable command
        : guardedArguments command

-- | The command of a guard's arguments, as 'guardArguments' gives them, and nothing for any other arguments.
guardedCommandOf :: [String] -> Maybe GuardedCommand
guardedCommandOf arguments = case arguments of
    mark : kind : place : executable : rest
        | mark == guardMark -> GuardedCommand <$> sessionOf kind <*> placeOf place <*> pure executable <*> pure rest
    _ -> Nothing
  where
    sessionOf :: String -> Maybe Bool
    sessionOf kind = case kind of
        "session" -> Just True
        "group" -> Just False
        _ -> Nothing

    placeOf :: String -> Maybe (Maybe FilePath)
    placeOf place = case place of
        "-" -> Just Nothing
        '=' : directory -> Just (Just directory)
        _ -> Nothing

-- | The first argument of a guard, which no documented option uses.
guardMark :: String
guardMark = "--infector-private-command-guard"

-- | A connected pair of @AF_UNIX@ stream sockets, where both descriptors close on exec.
controlPair :: IO (Fd, Fd)
controlPair = allocaArray 2 $ \descriptors -> do
    throwErrnoIfMinus1_ "socketpair" (socketPair unixDomain streamSocket 0 descriptors)
    ends <- peekArray 2 descriptors
    case map Fd ends of
        [campaign, guard] -> (campaign, guard) <$ (traverse_ (\end -> setFdOption end CloseOnExec True) [campaign, guard] `onException` traverse_ closeQuietly [campaign, guard])
        _ -> ioError (userError "socketpair gave no pair")

-- | Closes the descriptor, where a failure to close changes nothing.
closeQuietly :: Fd -> IO ()
closeQuietly descriptor = void (try @IOException (closeFd descriptor))

foreign import capi unsafe "sys/socket.h socketpair" socketPair :: CInt -> CInt -> CInt -> Ptr CInt -> IO CInt

foreign import capi unsafe "sys/socket.h value AF_UNIX" unixDomain :: CInt

foreign import capi unsafe "sys/socket.h value SOCK_STREAM" streamSocket :: CInt

-- | Whether the descriptor is an @AF_UNIX@ stream socket, even after its peer closes.
isControlSocket :: Fd -> IO Bool
isControlSocket descriptor = (/= 0) <$> controlSocket descriptor

foreign import ccall unsafe "infector_control_socket" controlSocket :: Fd -> IO CInt

{- | Sends every byte without waiting for room in the socket, and answers whether that worked.
A closed peer, a full socket, or any other failure answers 'False'.
-}
sendBytes :: Fd -> ByteString -> IO Bool
sendBytes descriptor bytes
    | ByteString.null bytes = pure True
    | otherwise = do
        sent <- unsafeUseAsCStringLen bytes $ \(pointer, size) -> sendSocket descriptor pointer (fromIntegral size) withoutWaiting
        errno <- getErrno
        case compare sent 0 of
            GT -> sendBytes descriptor (ByteString.drop (fromIntegral sent) bytes)
            LT | errno == eINTR -> sendBytes descriptor bytes
            _ -> pure False

foreign import capi unsafe "sys/socket.h send" sendSocket :: Fd -> Ptr CChar -> CSize -> CInt -> IO CSsize

foreign import capi unsafe "sys/socket.h value MSG_DONTWAIT" withoutWaiting :: CInt

-- | Up to this many bytes from the socket, waiting for them, where fewer arrive only at the socket's end or on a failure.
receiveBytes :: Fd -> Int -> IO ByteString
receiveBytes descriptor count = allocaBytes count $ \buffer -> do
    let receive :: Int -> IO Int
        receive received
            | received >= count = pure received
            | otherwise = do
                chunk <- either (\(_ :: IOException) -> 0) fromIntegral <$> try (fdReadBuf descriptor (buffer `plusPtr` received) (fromIntegral (count - received)))
                if chunk == 0 then pure received else receive (received + chunk)
    received <- receive 0
    ByteString.packCStringLen (castPtr buffer, received)

{- | Whether the child with this process ID ended, which leaves it unreaped.
A failure of the check fails with its errno.
-}
leaderEnded :: ProcessID -> IO Bool
leaderEnded leader = (== 1) <$> throwErrnoIfMinus1 "waitid" (leaderEndedC leader)

foreign import ccall unsafe "infector_leader_ended" leaderEndedC :: CPid -> IO CInt

-- | The campaign's request that starts the command.
startRequest :: ByteString
startRequest = "G"

-- | The campaign's request that sends the command's group @SIGTERM@.
terminateRequest :: ByteString
terminateRequest = "T"

-- | The campaign's request that sends the command's group @SIGKILL@.
killRequest :: ByteString
killRequest = "K"

-- | The guard's answer that the command started.
startedReply :: ByteString
startedReply = "A"

-- | The guard's answer that the command didn't start, with the errno of the failure, or 0 for a failure without one.
failedStartReply :: CInt -> ByteString
failedStartReply errno = "F" <> encodeNumber (fromIntegral errno)

-- | How the guard answered the request that starts the command.
type StartReply :: Type
data StartReply
    = -- | The command started.
      Started
    | -- | The command didn't start, for this errno.
      FailedToStart Errno
    | -- | The guard gave no valid answer.
      NoReply

-- | Waits for the guard's answer to the request that starts the command.
readStartReply :: Fd -> IO StartReply
readStartReply descriptor = do
    reply <- receiveBytes descriptor 1
    if reply == startedReply
        then pure Started
        else
            if reply == "F"
                then maybe NoReply (FailedToStart . Errno . fromIntegral) . decodeNumber <$> receiveBytes descriptor 4
                else pure NoReply

-- | The guard's report of the command's exit code.
exitReport :: ExitCode -> ByteString
exitReport code = exitMark <> encodeNumber number
  where
    number :: Int
    number = case code of
        ExitSuccess -> 0
        ExitFailure failure -> failure

{- | The command's exit code from the rest of the socket, read to its end, which must hold exactly the guard's report.
Anything else gives nothing.
-}
readExitReport :: Fd -> IO (Maybe ExitCode)
readExitReport descriptor = do
    rest <- receiveBytes descriptor 6
    pure (codeOf <$> (ByteString.stripPrefix exitMark rest >>= decodeNumber))
  where
    codeOf :: Int -> ExitCode
    codeOf number = if number == 0 then ExitSuccess else ExitFailure number

-- | The first byte of the guard's report of the command's exit code.
exitMark :: ByteString
exitMark = "E"

-- | The number as four bytes of a signed big-endian integer.
encodeNumber :: Int -> ByteString
encodeNumber number = ByteString.pack [fromIntegral (word `shiftR` shift) | shift <- [24, 16, 8, 0]]
  where
    word :: Word32
    word = fromIntegral (fromIntegral number :: Int32)

-- | The number of exactly four bytes of a signed big-endian integer.
decodeNumber :: ByteString -> Maybe Int
decodeNumber bytes
    | ByteString.length bytes == 4 = Just (fromIntegral (fromIntegral (ByteString.foldl' (\word byte -> word `shiftL` 8 .|. fromIntegral byte) 0 bytes :: Word32) :: Int32))
    | otherwise = Nothing
