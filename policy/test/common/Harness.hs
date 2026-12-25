{-# LANGUAGE OverloadedStrings #-}

-- | Fixture lookup, scratch directories, and verdict assertions shared by the policy suites.
module Harness (
    locateEnvironment,
    FixtureKind (..),
    fixture,
    withScratch,
    copyTree,
    assembleRepository,
    WarningConfiguration (..),
    assembleProject,
    assertFindings,
) where

import Control.Monad (unless)
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Infector.Policy.Gate (
    Diagnostic (diagnosticText),
    Environment (Environment, repositoryRoot),
    Gate (gateName),
    GateName (gateNameText),
    Rejection (Findings),
    Verdict (Rejected),
 )
import System.Directory (
    copyFile,
    createDirectoryIfMissing,
    doesDirectoryExist,
    doesFileExist,
    getCurrentDirectory,
    listDirectory,
 )
import System.FilePath (getSearchPath, takeDirectory, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure)

-- | The environment of this checkout, whose root is the parent of the package directory where cabal runs test suites.
locateEnvironment :: IO Environment
locateEnvironment = do
    packageDirectory <- getCurrentDirectory
    isPolicyPackage <- doesFileExist (packageDirectory </> "infector-policy.cabal")
    unless isPolicyPackage . assertFailure $
        "the policy suites must run from the policy package directory, not " <> packageDirectory
    Environment (takeDirectory packageDirectory) <$> getSearchPath

-- | Whether a fixture case shows a defect or its valid counterpart.
type FixtureKind :: Type
data FixtureKind = RejectedFixture | AcceptedFixture

-- | The directory of one fixture case, which must exist.
fixture :: Environment -> Gate -> FixtureKind -> FilePath -> IO FilePath
fixture environment gate kind caseName = do
    let directory =
            repositoryRoot environment
                </> "policy"
                </> "fixtures"
                </> Text.unpack (gateNameText (gateName gate))
                </> kindDirectory kind
                </> caseName
    present <- doesDirectoryExist directory
    unless present (assertFailure ("missing fixture directory " <> directory))
    pure directory
  where
    kindDirectory :: FixtureKind -> FilePath
    kindDirectory RejectedFixture = "rejected"
    kindDirectory AcceptedFixture = "accepted"

-- | Runs an action with a fresh directory outside the repository and removes it afterwards.
withScratch :: (FilePath -> IO a) -> IO a
withScratch = withSystemTempDirectory "infector-policy"

-- | Copies a file or a directory tree.
copyTree :: FilePath -> FilePath -> IO ()
copyTree = copyTreeWithout []

-- | Copies a file or a directory tree, leaving out every entry with one of these names.
copyTreeWithout :: [FilePath] -> FilePath -> FilePath -> IO ()
copyTreeWithout excluded source destination = do
    isDirectory <- doesDirectoryExist source
    if isDirectory
        then do
            createDirectoryIfMissing True destination
            entries <- listDirectory source
            for_ (filter (`notElem` excluded) entries) $ \entry ->
                copyTreeWithout excluded (source </> entry) (destination </> entry)
        else createDirectoryIfMissing True (takeDirectory destination) *> copyFile source destination

{- | Copies what the gates read from this checkout, without build output, into a scratch repository and returns its root.
The copy also holds @mise.toml@, whose required task restates six of the gates.
It holds the proof sources beside @proof/Check.hs@, since the plugin's compile suite tests the proof check wherever that script stands.
-}
assembleRepository :: Environment -> FilePath -> IO FilePath
assembleRepository environment scratch = do
    let root = scratch </> "repository"
    createDirectoryIfMissing True root
    for_ gateInputs $ \input ->
        copyTreeWithout ["dist-newstyle", "dist-infector"] (repositoryRoot environment </> input) (root </> input)
    pure root
  where
    gateInputs :: [FilePath]
    gateInputs =
        ["cabal.project", "cabal.project.freeze", "cabal", "fourmolu.yaml", ".hlint.yaml", "mise.toml", ".github" </> "workflows", "policy", "infector"]
            <> ["proof", "docs" </> "haddock-links.hs", "docs" </> "haddock-driver.hs"]

-- | Whether a scratch project imports the repository's warning configuration.
type WarningConfiguration :: Type
data WarningConfiguration = RepositoryWarnings | CompilerDefaults

-- | Copies a fixture package into a scratch project that builds from installed packages alone, and returns the project directory.
assembleProject :: Environment -> WarningConfiguration -> FilePath -> FilePath -> IO FilePath
assembleProject environment configuration package scratch = do
    let project = scratch </> "project"
        packageDirectory = takeFileName package
    copyTree package (project </> packageDirectory)
    Text.writeFile (project </> "cabal.project") . Text.unlines $
        ["packages: " <> Text.pack packageDirectory, "active-repositories: :none"]
            <> warningImport
    pure project
  where
    warningImport = case configuration of
        RepositoryWarnings ->
            ["import: " <> Text.pack (repositoryRoot environment </> "cabal" </> "warnings.project")]
        CompilerDefaults -> []

-- | Asserts a rejection with findings whose diagnostic contains every fragment.
assertFindings :: [Text] -> Verdict -> Assertion
assertFindings fragments verdict = case verdict of
    Rejected (Findings diagnostic) ->
        for_ fragments $ \fragment ->
            assertBool
                ("the diagnostic does not name " <> show fragment <> ":\n" <> Text.unpack (diagnosticText diagnostic))
                (fragment `Text.isInfixOf` diagnosticText diagnostic)
    _ -> assertFailure ("expected a rejection with findings naming " <> show fragments <> ", got " <> show verdict)
