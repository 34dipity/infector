{-# LANGUAGE DerivingStrategies #-}

-- | Why the harness refuses to start a session, which a test reports as an exception and never as a failed assertion.
module Harness.Refusal (HarnessRefusal (..)) where

import Control.Exception (Exception (displayException))
import Data.Kind (Type)

type HarnessRefusal :: Type
data HarnessRefusal
    = -- | The GHC that compiled this suite received no @-B@ argument, so the suite recorded no library directory.
      NoRecordedLibDir
    | {- | The recorded library directory lacks these files, so it doesn't belong to the linked @ghc@ library with this unit id.
      The directory comes first, and the unit id second.
      -}
      LibDirMismatch FilePath String [FilePath]
    | -- | The GHC that compiled this suite has no executable at this path, which stands beside its library directory.
      MissingExecutable FilePath
    | -- | The working directory, which this names, has no @fixtures@ directory, so it isn't the plugin package directory.
      MissingFixtures FilePath
    | -- | GHC left these arguments of the session's flags unparsed, or warned about the flags with this rendered message.
      UnusableFlags [String] String
    deriving stock (Show)

instance Exception HarnessRefusal where
    displayException refusal = case refusal of
        NoRecordedLibDir ->
            "harness: refusing to run, because the GHC that compiled this suite received no -B argument, so no library directory was recorded"
        LibDirMismatch directory unit missing ->
            "harness: refusing to run, because the library directory "
                <> directory
                <> " recorded when this suite compiled doesn't belong to the linked ghc library "
                <> unit
                <> "; missing: "
                <> unwords missing
                <> "; rebuild the suite with the GHC that cabal uses"
        MissingExecutable executable ->
            "harness: refusing to run, because the GHC that compiled this suite has no executable at " <> executable
        MissingFixtures directory ->
            "harness: refusing to run in "
                <> directory
                <> ", which has no fixtures directory; run this suite through cabal, which starts it in the plugin package directory"
        UnusableFlags leftovers warnings ->
            "harness: refusing to run, because GHC left the arguments "
                <> show leftovers
                <> " unparsed or warned about the flags: "
                <> warnings
