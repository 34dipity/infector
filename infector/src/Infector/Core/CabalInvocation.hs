{-# LANGUAGE DerivingStrategies #-}

{- | The arguments of the one @cabal@ invocation that builds the instrumented tree and captures the environment of each test suite.
The compiler flags of the plugin are the only footprint in the user's build, each passed as its own @--ghc-option@.
-}
module Infector.Core.CabalInvocation (
    CabalTestRequest (..),
    cabalTestArguments,
    cabalBuildTestsArguments,
    cabalTestCommands,
) where

import Data.Char (isSpace)
import Data.Kind (Type)
import Data.List (intercalate, unsnoc)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Protocol.Session (requireModuleOption)

-- | What the invocation needs to know.
type CabalTestRequest :: Type
data CabalTestRequest = CabalTestRequest
    { requestBuildDirectory :: FilePath
    , requestPluginPackageDb :: FilePath
    -- ^ The package database that holds the plugin's package.
    , requestPluginUnitId :: UnitId
    , requestSessionFile :: FilePath
    -- ^ The session file, which the plugin takes as its one option.
    , requestTestWrapper :: FilePath
    -- ^ The program that cabal runs each test suite through.
    , requestExtraArguments :: [String]
    -- ^ Additional Cabal arguments in the caller's order.
    }
    deriving stock (Eq, Show)

{- | Build the argument list for @cabal test all@ with a registered plugin, a session file, and a capture wrapper.
Each flag occupies one argument, including flags whose paths contain spaces.
The caller's extra arguments follow the wrapper and test output flags.
-}
cabalTestArguments :: CabalTestRequest -> [String]
cabalTestArguments = snd . cabalTestCommands Nothing

-- | Finish local library registrations before Cabal prepares any test environment.
cabalBuildTestsArguments :: CabalTestRequest -> [String]
cabalBuildTestsArguments = fst . cabalTestCommands Nothing

{- | Use the same plugin, session, and test wrapper for the build and capture invocations.
Cabal keeps the wrapper flag in each unit's configuration, so a build without it would make the capture configure every local unit again.
-}
cabalTestCommands :: Maybe FilePath -> CabalTestRequest -> ([String], [String])
cabalTestCommands library request =
    ( ["build", "all:tests"] <> flags <> extra
    , ["test", "all"] <> flags <> ["--test-show-details=direct"] <> extra
    )
  where
    extra = requestExtraArguments request
    flags = ["--builddir=" <> requestBuildDirectory request] <> map ghcOption (loader <> ["-fplugin-trustworthy"]) <> ["--test-wrapper=" <> requestTestWrapper request]
    unit = unitIdString (requestPluginUnitId request)
    session = requestSessionFile request
    sessionOption = "-fplugin-opt=" <> pluginModule <> ":" <> session
    loader = case library of
        Nothing -> ["-package-db=" <> databaseArgument, "-plugin-package-id=" <> unit, "-fplugin=" <> pluginModule, sessionOption]
        Just path -> ["-fplugin-library=" <> intercalate ";" [path, unit, pluginModule, show [requireModuleOption, session]], sessionOption]
    -- GHC trims trailing whitespace from an attached option value.
    database = requestPluginPackageDb request
    databaseArgument = case unsnoc database of
        Just (_, final) | isSpace final -> database <> "/"
        _ -> database

    ghcOption :: String -> String
    ghcOption option = "--ghc-option=" <> option

    unitIdString :: UnitId -> String
    unitIdString (UnitId text) = Text.unpack text

-- | The module of the plugin package that defines the plugin.
pluginModule :: String
pluginModule = "Infector.Plugin"
