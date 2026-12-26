{-# LANGUAGE OverloadedStrings #-}

module Infector.Adapter.PluginBuild (readProjectCompiler, provisionPlugin, registeredPluginLibrary) where

import Control.Exception (IOException, mask, onException, try, tryJust)
import Control.Monad (filterM, forM_, guard, void)
import Data.Aeson (eitherDecodeStrict, withObject, (.:), (.:?))
import Data.Aeson.Types (Parser, Value, parseEither)
import Data.Bifunctor (first)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Distribution.InstalledPackageInfo (hsLibraries, installedUnitId, libraryDynDirs, parseInstalledPackageInfo)
import Distribution.Types.UnitId (unUnitId)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hTryLock)
import Infector.Adapter.Supervisor (Ending (KilledAtOnce, TerminatedFirst), Supervisor, diagnosedText, retryUntil)
import Infector.BundledPlugin (bundledPluginBuild, pluginSources)
import Infector.Core.BuildPlan (BuildPlan (planCompilerId, planUnits), ComponentName (LibraryComponent), PlanComponent (componentName), PlanUnit (unitComponents, unitId, unitPackageName, unitStyle), UnitId (UnitId), decodeBuildPlan)
import Infector.Core.CampaignProgram (ProjectCompiler (ProjectCompiler))
import Infector.Core.CommandLine (PluginLocation (PluginLocation))
import Infector.Core.Pipeline (CompilerSettings (CompilerSettings), PluginLibraryFailure (NoSharedLibrary, UnreadableRegistration, UnreportedSettings), compilerSettings, renderPluginLibraryFailure)
import Infector.Core.Toolchain (Toolchain (Toolchain))
import Infector.Core.Workspace (buildDirectory)
import Infector.Protocol.Digest (digestOf, renderDigest)
import System.Directory (XdgDirectory (XdgCache), canonicalizePath, createDirectoryIfMissing, createDirectoryLink, doesFileExist, findExecutablesInDirectories, getXdgDirectory, removeDirectoryRecursive, renameFile)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (IOMode (ReadWriteMode), withFile)
import System.IO.Error (isDoesNotExistError)
import System.Info (os)
import System.Posix.Temp (mkdtemp)
import System.Process (CreateProcess (cwd, new_session), proc)

{- | Locate the shared object of the exact registered unit, expanding any package database variables.
The end of the standard error of a compiler or a @ghc-pkg@ that failed reaches the user, as 'diagnosedText' says.
-}
registeredPluginLibrary :: Supervisor -> FilePath -> FilePath -> PluginLocation -> IO (Either Text FilePath)
registeredPluginLibrary supervisor root compiler (PluginLocation database unit@(UnitId registered)) =
    first renderPluginLibraryFailure <$> do
        info <- outputOf UnreportedSettings compiler ["--info"]
        either (pure . Left) locate (info >>= compilerSettings)
  where
    outputOf :: PluginLibraryFailure -> FilePath -> [String] -> IO (Either PluginLibraryFailure String)
    outputOf failure program arguments = do
        (status, output) <- diagnosedText supervisor KilledAtOnce (proc program arguments){cwd = Just root}
        pure (if status == ExitSuccess then Right output else Left failure)

    locate :: CompilerSettings -> IO (Either PluginLibraryFailure FilePath)
    locate (CompilerSettings libDir version) = do
        tools <- findExecutablesInDirectories [takeDirectory libDir </> "bin", takeDirectory compiler] "ghc-pkg"
        let packageTool = case tools of
                tool : _ -> tool
                [] -> "ghc-pkg"
        description <- outputOf (UnreadableRegistration unit) packageTool ["--no-user-package-db", "--package-db=" <> database, "--ipid", "--expand-pkgroot", "describe", Text.unpack registered]
        case parseInstalledPackageInfo . encodeUtf8 . Text.pack <$> description of
            Right (Right (_, info)) | unUnitId (installedUnitId info) == Text.unpack registered -> do
                let extension :: String
                    extension = if os == "darwin" then "dylib" else "so"
                    candidates = [directory </> ("lib" <> name <> "-ghc" <> Text.unpack version) <.> extension | directory <- libraryDynDirs info, name <- hsLibraries info]
                found <- filterM doesFileExist candidates
                pure $ case found of
                    path : _ -> Right path
                    [] -> Left (NoSharedLibrary unit)
            _ -> pure (Left (UnreadableRegistration unit))

{- | Read the compiler once for plugin loading and interface verification.
Cabal runs in a session of its own and ends as a building child does, as every cabal that infector starts.
The end of a failed command's standard error reaches the user, as 'diagnosedText' says.
-}
readProjectCompiler :: Supervisor -> FilePath -> IO (Maybe ProjectCompiler)
readProjectCompiler supervisor root = do
    result <- tryJust (guard . isDoesNotExistError) $ diagnosedText supervisor TerminatedFirst (proc "cabal" ["path", "--compiler-info", "--output-format=json", "--builddir=" <> buildDirectory root, "--project-dir=."]){cwd = Just root, new_session = True}
    case result of
        Left () -> pure Nothing
        Right (ExitSuccess, output) -> either fail (pure . Just) (eitherDecodeStrict (encodeUtf8 (Text.pack output)) >>= parseEither compilerInfo)
        Right _ -> fail "cabal path did not identify a compiler"

{- | The registration of the bundled plugin for this compiler and the tag of its binary interface, built offline once into infector's cache and reused afterward.
A build holds the cache entry's lock, which a campaign polls while another process holds it, and a build that didn't complete removes its attempt.
A removal after an exception, such as the interruption of the build, never replaces that exception, so an attempt that it can't remove stays behind.
-}
provisionPlugin :: Supervisor -> FilePath -> Text -> IO (Either Text PluginLocation)
provisionPlugin supervisor compiler abi = do
    cache <- getXdgDirectory XdgCache "infector"
    let key = cache </> Text.unpack (renderDigest bundledPluginBuild) </> Text.unpack (renderDigest (digestOf (encodeUtf8 abi)))
        ready = key </> "ready"
    createDirectoryIfMissing True key
    withFile (key </> "build.lock") ReadWriteMode $ \lock -> do
        retryUntil supervisor (pure ()) (hTryLock lock ExclusiveLock)
        cached <- tryJust (guard . isDoesNotExistError) $ do
            attempt <- canonicalizePath ready
            registration (attempt </> "dist")
        case cached of
            Right (Right location) -> pure (Right location)
            _ -> mask $ \restore -> do
                attempt <- mkdtemp (key </> "build-XXXXXX")
                result <- restore (buildPlugin supervisor compiler attempt) `onException` discard attempt
                case result of
                    Left _ -> removeDirectoryRecursive attempt
                    Right _ -> do
                        let pending = attempt </> "ready"
                        (createDirectoryLink attempt pending >> renameFile pending ready) `onException` discard attempt
                pure result
  where
    discard :: FilePath -> IO ()
    discard attempt = void (try @IOException (removeDirectoryRecursive attempt))

compilerInfo :: Value -> Parser ProjectCompiler
compilerInfo = withObject "cabal path" $ \info -> do
    compiler <- info .: "compiler"
    toolchain <- Toolchain <$> compiler .: "id" <*> info .: "cabal-version"
    ProjectCompiler <$> compiler .: "path" <*> pure toolchain <*> compiler .:? "abi-tag"

{- | Builds the bundled plugin offline into the directory with cabal, which runs in a session of its own and ends as a building child does.
The end of a failed build's standard error reaches the user, as 'diagnosedText' says.
-}
buildPlugin :: Supervisor -> FilePath -> FilePath -> IO (Either Text PluginLocation)
buildPlugin supervisor compiler directory = do
    forM_ pluginSources $ \(path, bytes) -> do
        createDirectoryIfMissing True (takeDirectory (directory </> path))
        ByteString.writeFile (directory </> path) bytes
    let config = directory </> "cabal.config"
        project = directory </> "cabal.project"
        dist = directory </> "dist"
    ByteString.writeFile config "active-repositories: :none\n"
    ByteString.writeFile project "packages: .\nactive-repositories: :none\n"
    (status, _) <- diagnosedText supervisor TerminatedFirst ((proc "cabal" ["--config-file=" <> config, "build", "lib:infector-plugin", "--offline", "--project-file=" <> project, "--builddir=" <> dist, "--with-compiler=" <> compiler]){cwd = Just directory, new_session = True})
    case status of
        ExitSuccess -> registration dist
        _ -> pure (Left "the offline build of lib:infector-plugin failed")

registration :: FilePath -> IO (Either Text PluginLocation)
registration dist = do
    bytes <- ByteString.readFile (dist </> "cache" </> "plan.json")
    case decodeBuildPlan bytes of
        Right plan
            | [unit] <- [unitId u | u <- planUnits plan, unitPackageName u == "infector-plugin", unitStyle u == Just "local", any ((== LibraryComponent) . componentName) (unitComponents u)] -> do
                let db = dist </> "packagedb" </> Text.unpack (planCompilerId plan)
                    UnitId name = unit
                registered <- and <$> traverse doesFileExist [db </> Text.unpack name <.> "conf", db </> "package.cache"]
                pure $ if registered then Right (PluginLocation db unit) else Left "missing plugin package registration"
        _ -> pure (Left "the offline build plan did not identify one plugin library")
