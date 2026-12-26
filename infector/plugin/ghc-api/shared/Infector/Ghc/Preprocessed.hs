{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Match logical source lines to physical positions in GHC's input.
module Infector.Ghc.Preprocessed (SourceBuffer, sourceBuffer, sourceFileAt, positionFailure, tokenContext, confirmsReplacement) where

import Control.Monad (guard)
import Data.ByteString qualified as Bytes
import Data.Char (digitToInt, isOctDigit, isSpace)
import Data.Kind (Type)
import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import GHC.Driver.Env (HscEnv (hsc_dflags, hsc_logger, hsc_tmpfs))
import GHC.Driver.Pipeline.Execute (runCppPhase)
import GHC.Driver.Session (DynFlags (includePaths, tmpDir), IncludeSpecs (includePathsQuote))
import GHC.SysTools.Tasks (runUnlit)
import GHC.Utils.CliOption (Option (FileOption, Option))
import GHC.Utils.Logger (pushLogHook)
import GHC.Utils.TmpFs (TempFileLifetime (TFL_CurrentModule), newTempName)
import Infector.Protocol.MutantIdentity (SourceSpan, sourceSpan, spanStartLine)
import Infector.Protocol.SourceText (SourceText, patchLine, patchSpan, spanContext, spanOffsets)
import System.FilePath (takeDirectory, takeExtension)
import Text.ParserCombinators.ReadP (ReadP, between, char, gather, many, munch1, readP_to_S, satisfy, (<++))
import Text.Read (readMaybe)

type SourceBuffer :: Type
data SourceBuffer = Original | Unmapped | Preprocessed Preprocessing [Line] LinePositions
    deriving stock (Show)

type Preprocessing :: Type
data Preprocessing = CppOnly | UnlitOnly | UnlitThenCpp
    deriving stock (Eq, Show)

-- | A repeated logical line has no unique physical position.
type LinePositions :: Type
type LinePositions = Map (Text, Int) (Maybe (Int, MarkerFile, Text))

type MappedToken :: Type
data MappedToken = MappedToken (Int, Int) MarkerFile Text Text

type Line :: Type
data Line = Line MarkerFile Int Text deriving stock (Eq, Show)

-- | GHC's span spelling, the filesystem path, and the preprocessor's quoted spelling.
type MarkerFile :: Type
data MarkerFile = MarkerFile {spanName :: Text, sourceName :: Text, quotedName :: Text} deriving stock (Eq, Show)

noFile :: MarkerFile
noFile = MarkerFile "" "" "\"\""

sourceBuffer :: Maybe FilePath -> Bool -> Text -> Maybe Text -> SourceBuffer
sourceBuffer sourcePath cpp original buffer = case buffer of
    Just contents
        | Just phases <- preprocessing ->
            let rows = locatedLines contents
                positions = Map.fromListWith (\_ _ -> Nothing) [((spanName file, number), Just (offset, file, row)) | (offset, Line file number row) <- rows]
             in Preprocessed phases (map snd rows) positions
        | contents == original -> Original
    _ -> Unmapped
  where
    preprocessing = case (takeExtension <$> sourcePath, cpp) of
        (Just ".lhs", True) -> Just UnlitThenCpp
        (Just ".lhs", False) -> Just UnlitOnly
        (_, True) -> Just CppOnly
        (_, False) -> Nothing

-- | Keep the actual lines in emission order, including their coordinates across includes.
locatedLines :: Text -> [(Int, Line)]
locatedLines = catMaybes . snd . mapAccumL step (0, noFile, 1) . Text.splitOn "\n"
  where
    step (offset, file, number) row =
        let next = offset + Text.length row + 1
         in case marker row of
                Just (n, path) -> ((next, path, n), Nothing)
                Nothing -> ((next, file, number + 1), Just (offset, Line file number row))

marker :: Text -> Maybe (Int, MarkerFile)
marker row = do
    directive <- Text.stripPrefix "#" row
    let (command, arguments) = Text.break isSpace (Text.stripStart directive)
        (digits, rest) = if command == "line" then Text.break isSpace (Text.stripStart arguments) else (command, arguments)
    number <- readMaybe (Text.unpack digits)
    case readP_to_S (gather (between (char '"') (char '"') (many filenamePart))) (Text.unpack (Text.stripStart rest)) of
        [((quoted, parts), _)] -> do
            path <- either (const Nothing) Just (decodeUtf8' (Bytes.concat (map snd parts)))
            pure (number, MarkerFile (Text.concat (map fst parts)) path (Text.pack quoted))
        _ -> Nothing

{- | The C preprocessor quotes UTF-8 bytes in octal, while GHC's lexer simply removes each backslash.
GHC also escapes apostrophes in the filename it passes to unlit.
-}
filenamePart :: ReadP (Text, Bytes.ByteString)
filenamePart = literal <++ (char '\\' *> (octal <++ escaped))
  where
    literal = asText <$> munch1 (`notElem` ("\"\\" :: String))
    escaped = asText . pure <$> satisfy (`elem` ("\"\\'" :: String))
    asText characters = let piece = Text.pack characters in (piece, encodeUtf8 piece)
    octal = do
        a <- satisfy (`elem` ['0' .. '3'])
        b <- satisfy isOctDigit
        c <- satisfy isOctDigit
        let byte = (digitToInt a * 8 + digitToInt b) * 8 + digitToInt c
        pure (Text.pack [a, b, c], Bytes.singleton (fromIntegral byte))

-- | Resolve the compiler spelling only when one line marker identifies its source.
sourceFileAt :: SourceBuffer -> Text -> Int -> Text
sourceFileAt (Preprocessed _ _ positions) file number
    | Just (Just (_, name, _)) <- Map.lookup (file, number) positions = sourceName name
sourceFileAt _ file _ = file

positionFailure :: SourceBuffer -> SourceText -> Text -> SourceSpan -> Maybe (Int, Int) -> Text -> Maybe Text
positionFailure buffer source file site offsets original = case buffer of
    Original
        | Just actual <- offsets, Just actual == spanOffsets source site -> Nothing
        | otherwise -> Just "displaced"
    Unmapped -> Just "preprocessed"
    Preprocessed phases _ positions
        | Just (MappedToken actual _ _ _) <- mappedToken phases positions source file site original, offsets == Just actual -> Nothing
        | otherwise -> Just "preprocessed"

-- | Give the lexer the actual input surrounding a verified source token.
tokenContext :: SourceBuffer -> SourceText -> Text -> SourceSpan -> Text -> Maybe (Text, Text)
tokenContext Original source _ site _ = spanContext source site
tokenContext (Preprocessed phases _ positions) source file site original = do
    MappedToken _ _ prefix suffix <- mappedToken phases positions source file site original
    pure (prefix, suffix)
tokenContext Unmapped _ _ _ _ = Nothing

-- | Keep the emitted text on each side of a source token with the same offsets and adjacent characters.
mappedToken :: Preprocessing -> LinePositions -> SourceText -> Text -> SourceSpan -> Text -> Maybe MappedToken
mappedToken phases positions source file site original = do
    let number = spanStartLine site
    (offset, name, emitted) <- Map.findWithDefault Nothing (file, number) positions
    (written, _) <- patchLine source site original original
    start <- either (const Nothing) Just (sourceSpan number 1 number 1)
    (lineStart, _) <- spanOffsets source start
    (a, b) <- spanOffsets source site
    let startIndex = a - lineStart
        endIndex = b - lineStart
        (prefix, rest) = Text.splitAt startIndex emitted
        (token, suffix) = Text.splitAt (b - a) rest
        writtenPrefix = Text.take startIndex written
        birdTrack = phases /= CppOnly && writtenPrefix == ">" && prefix == " "
    guard (token == original)
    guard (birdTrack || Text.takeEnd 1 prefix == Text.takeEnd 1 writtenPrefix)
    guard (Text.take 1 suffix == Text.take 1 (Text.drop endIndex written))
    pure (MappedToken (offset + startIndex, offset + endIndex) name prefix suffix)

-- | Replay the source edit through the module's preprocessors before installing the switch.
confirmsReplacement :: SourceBuffer -> HscEnv -> DynFlags -> Text -> SourceText -> SourceSpan -> Text -> Text -> IO Bool
confirmsReplacement (Preprocessed phases rows positions) env flags file source site original replacement
    | Right edited <- patchSpan source site original replacement
    , Just (MappedToken _ name prefix suffix) <- mappedToken phases positions source file site original = do
        processed <- decodeUtf8' <$> preprocessEdit phases env flags name edited
        let patched line@(Line path number _)
                | path == name && number == spanStartLine site = Line path number (prefix <> replacement <> suffix)
                | otherwise = line
        -- GHC creates a fresh macro header for each pass, with empty output lines.
        let comparable line@(Line path number row)
                | path /= name && Text.null row = Line noFile number row
                | otherwise = line
        pure (fmap (map (comparable . snd) . locatedLines) processed == Right (map (comparable . patched) rows))
    | otherwise = pure False
confirmsReplacement Original _ _ _ _ _ _ _ = pure True
confirmsReplacement Unmapped _ _ _ _ _ _ _ = pure False

-- | The suffix of an edited copy, which GHC deletes, while it keeps a temporary file with the suffix of a Haskell source.
editedCopy :: String
editedCopy = "edited"

preprocessEdit :: Preprocessing -> HscEnv -> DynFlags -> MarkerFile -> Text -> IO Bytes.ByteString
preprocessEdit phases env flags name edited = case phases of
    CppOnly -> do
        input <- temporary editedCopy
        Bytes.writeFile input (encodeUtf8 ("#line 1 " <> quotedName name <> "\n" <> edited))
        let includes = includePaths flags
            directory = takeDirectory (Text.unpack (sourceName name))
        cpp flags{includePaths = includes{includePathsQuote = directory : includePathsQuote includes}} input
    UnlitOnly -> unlit >>= Bytes.readFile
    UnlitThenCpp -> unlit >>= cpp flags
  where
    logger = pushLogHook (\_ _ _ _ _ -> pure ()) (hsc_logger env)
    temps = hsc_tmpfs env
    temporary = newTempName logger temps (tmpDir flags) TFL_CurrentModule

    unlit = do
        input <- temporary editedCopy
        output <- temporary "lpp"
        Bytes.writeFile input (encodeUtf8 edited)
        -- GHC passes the escaped source name to unlit without its enclosing quotes.
        let header = Text.unpack (Text.dropEnd 1 (Text.drop 1 (quotedName name)))
        runUnlit logger flags [Option "-h", Option header, FileOption "" input, FileOption "" output]
        pure output

    -- GHC's own phase chooses the options of the Haskell preprocessor, whose fields differ between GHC 9.10.1 and later releases.
    cpp options input = do
        output <- temporary "hspp"
        Bytes.readFile =<< runCppPhase env{hsc_dflags = options, hsc_logger = logger} input output
