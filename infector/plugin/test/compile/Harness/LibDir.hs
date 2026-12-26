{-# LANGUAGE TemplateHaskell #-}

{- | The library directory of the GHC that compiled this suite, which the in-process sessions must use.
The executables of that GHC stand in a directory beside it, so a test starts them without the search path.
-}
module Harness.LibDir (checkedLibDir, compilerProcess, scriptProcess) where

import Control.Exception (throwIO)
import Control.Monad (filterM)
import GHC.Settings.Config (cProjectUnitId)
import Harness.FindLibDir (runningLibDir)
import Harness.Refusal (HarnessRefusal (LibDirMismatch, MissingExecutable, NoRecordedLibDir))
import Language.Haskell.TH.Syntax (lift, runIO)
import System.Directory (doesFileExist, exeExtension)
import System.FilePath (dropTrailingPathSeparator, takeDirectory, (<.>), (</>))
import System.Process (CreateProcess, proc)

-- | The directory that the compiling GHC named with its last @-B@ argument.
recordedLibDir :: Maybe FilePath
recordedLibDir = $(runIO runningLibDir >>= lift)

{- | The recorded directory, after a check that it holds GHC's @settings@ and the package database entry of the linked @ghc@ library.
Throws a 'HarnessRefusal' that names the directory and the missing files otherwise.
-}
checkedLibDir :: IO FilePath
checkedLibDir = case recordedLibDir of
    Nothing -> throwIO NoRecordedLibDir
    Just directory -> do
        let required = [directory </> "settings", directory </> "package.conf.d" </> cProjectUnitId <.> "conf"]
        missing <- filterM (fmap not . doesFileExist) required
        if null missing then pure directory else throwIO (LibDirMismatch directory cProjectUnitId missing)

-- | The GHC that compiled this suite, with its library directory and these arguments.
compilerProcess :: [String] -> IO CreateProcess
compilerProcess arguments = do
    directory <- checkedLibDir
    compiler <- checkedExecutable directory "ghc"
    pure (proc compiler (("-B" <> directory) : arguments))

-- | The script runner of the GHC that compiled this suite, which runs the script with that GHC and these arguments.
scriptProcess :: FilePath -> [String] -> IO CreateProcess
scriptProcess script arguments = do
    directory <- checkedLibDir
    compiler <- checkedExecutable directory "ghc"
    runner <- checkedExecutable directory "runghc"
    pure (proc runner ("-f" : compiler : script : arguments))

{- | The executable with this name of the GHC with this library directory.
Each supported GHC installs its executables in the directory @bin@ beside its library directory.
Throws a 'HarnessRefusal' that names the path when no file stands there.
-}
checkedExecutable :: FilePath -> String -> IO FilePath
checkedExecutable directory name = do
    let executable = takeDirectory (dropTrailingPathSeparator directory) </> "bin" </> name <.> exeExtension
    present <- doesFileExist executable
    if present then pure executable else throwIO (MissingExecutable executable)
