{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | What a GHC interface records about the source and the files that its compilation used, read from the lines of @ghc --show-iface@.
The compiler that prints the text decides where the usage entries stand, and the header of the text shows that layout.
-}
module Infector.Core.InterfaceUsage (
    InterfaceUsage (..),
    UsageLayout (..),
    usageLayout,
    readInterfaceUsage,
) where

import Data.Kind (Type)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.Digest (Digest, parseDigest)

-- | The source fingerprint and the exact file entries that an interface records.
type InterfaceUsage :: Type
data InterfaceUsage = InterfaceUsage !(Maybe Digest) !(Set Text)
    deriving stock (Eq, Show)

-- | Where the compiler that printed an interface put its usage entries and how it spelled the source hash.
type UsageLayout :: Type
data UsageLayout
    = -- | GHC 9.14 lists the entries in the header from the field @usages:@ to the field @orphan hash:@, and it spells the hash @src hash:@.
      UsagesInHeader
    | -- | GHC 9.10 and 9.12 print each entry from the start of a line right after the dependencies, and they spell the hash @src_hash:@.
      UsagesAfterDependencies
    deriving stock (Eq, Show)

{- | The layout that these header lines show, which are the lines before the first line @exports:@.
The field @usages:@ shows the layout of GHC 9.14.
The field @src_hash:@ shows the layout of GHC 9.10 and 9.12.
A header with both fields or with neither shows no layout.
-}
usageLayout :: [Text] -> Maybe UsageLayout
usageLayout header = case (holds "  usages:", holds "  src_hash:") of
    (True, False) -> Just UsagesInHeader
    (False, True) -> Just UsagesAfterDependencies
    _ -> Nothing
  where
    holds :: Text -> Bool
    holds field = any (Text.isPrefixOf field) header

{- | The usage that these lines of @ghc --show-iface@ record in the layout of their header, and nothing for a header without a layout.
In the header of GHC 9.14, the field @usages:@ holds the entries.
After the dependencies of GHC 9.10 and 9.12, the entries end at the first line that neither starts an entry nor continues one with a space.
An entry there starts with @import@, @addDependentFile@, @merged@, or @implementation@, and only the import of a module of the same unit continues.
A file entry there counts only from the start of its line, so a continuation line never counts.
In either layout, an incomplete file entry invalidates all file entries because a path can span lines.
The source hash is the one field of the layout's spelling in the header, of 32 hexadecimal digits, of which the first 16 make the digest.
-}
readInterfaceUsage :: [Text] -> InterfaceUsage
readInterfaceUsage text = case usageLayout header of
    Just UsagesInHeader -> InterfaceUsage (sourceHash "  src hash: ") (fileEntries (map entry headerEntries))
    Just UsagesAfterDependencies -> InterfaceUsage (sourceHash "  src_hash: ") (fileEntries trailingEntries)
    Nothing -> InterfaceUsage Nothing Set.empty
  where
    header, afterHeader :: [Text]
    (header, afterHeader) = break (Text.isPrefixOf "exports:") text

    headerEntries :: [Text]
    headerEntries = takeWhile (not . Text.isPrefixOf "  orphan hash:") (dropWhile (not . Text.isPrefixOf "  usages:") header)

    entry :: Text -> Text
    entry line = Text.dropWhileEnd (\character -> character == ',' || character == ']') (Text.strip (fromMaybe line (Text.stripPrefix "  usages: [" line)))

    trailingEntries :: [Text]
    trailingEntries = takeWhile (\line -> continues line || any (`Text.isPrefixOf` line) ["import ", "addDependentFile ", "merged ", "implementation "]) (dropWhile continues (drop 1 (dropWhile (not . Text.isPrefixOf "family instance modules:") afterHeader)))

    continues :: Text -> Bool
    continues = Text.isPrefixOf " "

    sourceHash :: Text -> Maybe Digest
    sourceHash field = case [hash | line <- header, Just hash <- [Text.stripPrefix field line]] of
        [hash] -> readFingerprint hash
        _ -> Nothing

-- | GHC prints a path verbatim, so only a closing quote and a full fingerprint on the same line establish the end of a file entry.
fileEntries :: [Text] -> Set Text
fileEntries entries
    | all (complete . snd) files = Set.fromList (map fst files)
    | otherwise = Set.empty
  where
    files = [(line, rest) | line <- entries, Just rest <- [Text.stripPrefix "addDependentFile \"" line]]
    complete rest = not (Text.null quoted) && isJust (readFingerprint hash)
      where
        (quoted, hash) = Text.breakOnEnd "\" " rest

-- | The first word of a fingerprint with two complete hexadecimal words.
readFingerprint :: Text -> Maybe Digest
readFingerprint hash
    | (high, low) <- Text.splitAt 16 hash, Right digest <- parseDigest high, Right _ <- parseDigest low = Just digest
    | otherwise = Nothing
