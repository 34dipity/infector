{-# LANGUAGE DerivingStrategies #-}

{- | What a GHC interface records about the source and the files that its compilation used.
The project compiler reads the binary interface and answers with one Haskell value, so a path keeps its exact characters.
-}
module Infector.Core.InterfaceUsage (
    InterfaceUsage (..),
    readInterfaceUsage,
) where

import Data.Kind (Type)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Fingerprint (Fingerprint (Fingerprint))
import Infector.Protocol.Digest (Digest, fingerprintDigest)
import Text.Read (readMaybe)

-- | The source digest and the exact path and fingerprint of each file dependency that an interface records.
type InterfaceUsage :: Type
data InterfaceUsage = InterfaceUsage !(Maybe Digest) !(Set (FilePath, Fingerprint))
    deriving stock (Eq, Show)

{- | The usage in a compiler's response, which is the shown pair of the source fingerprint and the file dependencies.
Text around the pair or one malformed fingerprint rejects the whole response.
-}
readInterfaceUsage :: String -> Maybe InterfaceUsage
readInterfaceUsage response = do
    (source, files) <- readMaybe @(Maybe String, [(FilePath, String)]) response
    digest <- traverse (fmap fingerprintDigest . readFingerprint) source
    InterfaceUsage digest . Set.fromList <$> traverse (traverse readFingerprint) files

-- | The fingerprint that GHC shows as exactly 32 lowercase hexadecimal digits.
readFingerprint :: String -> Maybe Fingerprint
readFingerprint digits
    | length digits == 32 && all (`elem` hexadecimal) digits = Fingerprint <$> word high <*> word low
    | otherwise = Nothing
  where
    hexadecimal = ['0' .. '9'] <> ['a' .. 'f']
    (high, low) = splitAt 16 digits

    word :: String -> Maybe Word64
    word half = readMaybe ("0x" <> half)
