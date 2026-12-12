{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The toolchains that the bundled plugin serves.
A toolchain is the GHC and the cabal-install that @cabal path@ reports for a project.
The plugin serves a release of a served series unless the release precedes the earliest release that the plugin serves in that series.
It serves every combination of such a GHC release and such a cabal-install release.
-}
module Infector.Core.Toolchain (
    Toolchain (..),
    Series (..),
    Release (..),
    ServedToolchains (..),
    servedToolchains,
    ghcRelease,
    cabalInstallRelease,
    servesToolchain,
    renderRelease,
) where

import Data.Char (digitToInt, isDigit)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)

-- | A compiler id such as @ghc-9.14.2@ and the version of cabal-install, as @cabal path@ prints them.
type Toolchain :: Type
data Toolchain = Toolchain
    { toolchainCompiler :: Text
    , toolchainCabal :: Text
    }
    deriving stock (Eq, Show)

-- | A release series, the first two components of a version, such as 9.12 of GHC 9.12.4.
type Series :: Type
data Series = Series Natural Natural
    deriving stock (Eq, Ord, Show)

{- | A release as its series and the components after them, such as 9.12 and 4 of GHC 9.12.4.
The order compares the series and then the later components, so a release without later components precedes every release of its series.
-}
type Release :: Type
data Release = Release Series [Natural]
    deriving stock (Eq, Ord, Show)

-- | The earliest served release of each served series of GHC and of cabal-install.
type ServedToolchains :: Type
data ServedToolchains = ServedToolchains
    { servedGhc :: NonEmpty Release
    , servedCabalInstall :: NonEmpty Release
    }
    deriving stock (Eq, Show)

{- | The one definition of the served toolchains, which both the check and its failure read.
The cache of the plugin needs the binary interface tag, which @cabal path@ of cabal-install 3.16.0.0 doesn't report.
-}
servedToolchains :: ServedToolchains
servedToolchains = ServedToolchains (Release (Series 9 10) [] :| [Release (Series 9 12) [], Release (Series 9 14) []]) (Release (Series 3 16) [1, 0] :| [Release (Series 3 18) []])

{- | The GHC release that a compiler id names.
The id, such as @ghc-9.12.4@, is @ghc-@ followed by a version of exactly three components.
Its last component is at least 1, because a prerelease of GHC has 0 there and its date after it.
Another compiler and text around the id give nothing.
-}
ghcRelease :: Text -> Maybe Release
ghcRelease compilerId = case Text.stripPrefix "ghc-" compilerId >>= versionComponents of
    Just [major, minor, patch] | patch >= 1 -> Just (Release (Series major minor) [patch])
    _ -> Nothing

-- | The cabal-install release that a version of exactly four components names, such as @3.16.1.0@.
cabalInstallRelease :: Text -> Maybe Release
cabalInstallRelease version = case versionComponents version of
    Just [major, minor, patch, revision] -> Just (Release (Series major minor) [patch, revision])
    _ -> Nothing

-- | Whether the bundled plugin serves the toolchain: both texts name releases, and each release is a served release or a later one of the same series.
servesToolchain :: ServedToolchains -> Toolchain -> Bool
servesToolchain (ServedToolchains ghc cabal) (Toolchain compiler version) =
    servedBy ghc (ghcRelease compiler) && servedBy cabal (cabalInstallRelease version)
  where
    servedBy :: NonEmpty Release -> Maybe Release -> Bool
    servedBy served = maybe False (\found -> any (fromEarliest found) served)

    fromEarliest :: Release -> Release -> Bool
    fromEarliest found@(Release series _) earliest@(Release servedSeries _) = series == servedSeries && found >= earliest

-- | A release as its components joined by dots, such as @3.16.1.0@, and a release without components after its series as the series, such as @3.18@.
renderRelease :: Release -> Text
renderRelease (Release (Series major minor) later) = Text.intercalate "." (map (Text.pack . show) (major : minor : later))

{- | The components of a version: ASCII digits without a leading zero, separated by single dots.
Any other text gives nothing.
-}
versionComponents :: Text -> Maybe [Natural]
versionComponents = traverse component . Text.splitOn "."
  where
    component :: Text -> Maybe Natural
    component digits
        | Text.null digits || not (Text.all isDigit digits) = Nothing
        | Text.length digits > 1 && Text.isPrefixOf "0" digits = Nothing
        | otherwise = Just (Text.foldl' (\value digit -> value * 10 + fromIntegral (digitToInt digit)) 0 digits)
