{-# LANGUAGE OverloadedStrings #-}

{- | Builds of the switch fixture programs with and without the plugin, the runs of their executables, the manifests that a build must write, and patched copies of a program.
Each build links the program's executable at the same path in its workspace, so a test needs one workspace per build.
-}
module SwitchBuilds (
    buildPlain,
    plainRequest,
    buildInstrumented,
    buildWith,
    catalogPlugin,
    programSession,
    instrumentedRequest,
    runProgram,
    printing,
    activeEnvironment,
    moduleManifest,
    moduleManifestSkipping,
    Compilation (IsolatedPlugin, WithObserver),
    expectedModuleManifest,
    siteId,
    traceDirectory,
    listing,
    emptyFiles,
    executableIn,
    patchedCopy,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import GHC.Driver.Plugins (Plugin)
import Harness.Session (
    CompileRequest (CompileRequest, requestCoreDump, requestOptimisation, requestOutput, requestOutputDirectory, requestPlugin, requestTargets, requestUnitId),
    CompileResult,
    Harness,
    Optimisation,
    Output (Executable),
    PluginUse (WithPlugin, WithoutPlugin),
    compile,
 )
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot, workspaceUnitId), copyFixture, runExecutable)
import Infector.Ghc.Catalog (Catalog)
import Infector.Ghc.Plugin (mkPlugin)
import Infector.Plugin (plugin)
import Infector.Plugin qualified as Product
import Infector.Protocol.BooleanProof (ProofInput (PeerProof))
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation, instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions),
    MutantRecord (mutantOriginal, mutantReplacement, mutantSpan),
    RejectedCandidate,
    SkippedRegion,
    withProofInputs,
 )
import Infector.Protocol.MutantIdentity (MutantId, parseMutantId)
import Infector.Protocol.SourceText (patchSpan, sourceText)
import Outcomes (assertCompiled)
import PluginSessions (SessionFile (sessionPath), manifestOf, writeSessionFile)
import SwitchPrograms (ExpectedModule (expectedFile, expectedRejected, expectedSites), Program (programDirectory, programModules), Site (siteOccurrence, siteVariant), mutantIdFor, mutantRecord)
import System.Directory (createDirectory, listDirectory)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (dropExtension, takeFileName, (</>))
import Test.Tasty.HUnit (Assertion, assertFailure)

-- | Compiles the program and links its executable without the plugin, and expects the compilation to succeed.
buildPlain :: Harness -> Workspace -> Optimisation -> Program -> Assertion
buildPlain harness workspace optimisation program = compile harness (plainRequest workspace optimisation program) >>= assertCompiled

plainRequest :: Workspace -> Optimisation -> Program -> CompileRequest
plainRequest workspace optimisation program =
    CompileRequest
        { requestOptimisation = optimisation
        , requestPlugin = WithoutPlugin
        , requestOutput = Executable (executableIn workspace)
        , requestOutputDirectory = workspaceOutput workspace
        , requestUnitId = workspaceUnitId workspace
        , requestTargets = targetsOf program
        , requestCoreDump = False
        }

{- | The plugin use that registers the product's plugin alone, or the plugin with this catalog in place of the product's.
The plugin with another catalog carries the product's identity.
-}
catalogPlugin :: Maybe Catalog -> Plugin -> [String] -> PluginUse
catalogPlugin catalog productPlugin = case catalog of
    Nothing -> WithPlugin productPlugin
    Just other -> WithPlugin (mkPlugin other Product.identity)

-- | 'buildWith' the plugin alone.
buildInstrumented :: Harness -> Workspace -> Optimisation -> Program -> [FilePath] -> IO (CompileResult, SessionFile)
buildInstrumented = buildWith WithPlugin

{- | Compiles the program and links its executable with the plugin, registered the given way with its options, and expects the compilation to succeed.
The session's root is the program's directory, and its mutable files are these files of the program.
-}
buildWith :: (Plugin -> [String] -> PluginUse) -> Harness -> Workspace -> Optimisation -> Program -> [FilePath] -> IO (CompileResult, SessionFile)
buildWith use harness workspace optimisation program mutable = do
    session <- programSession workspace program mutable
    result <- compile harness (instrumentedRequest use workspace optimisation program session)
    assertCompiled result
    pure (result, session)

-- | Writes the session whose root is the program's directory and whose mutable files are these files of the program.
programSession :: Workspace -> Program -> [FilePath] -> IO SessionFile
programSession workspace program mutable = writeSessionFile workspace (programDirectory program) (map (programDirectory program </>) mutable)

-- | The request that compiles the program and links its executable with the plugin, registered the given way with this session as its option.
instrumentedRequest :: (Plugin -> [String] -> PluginUse) -> Workspace -> Optimisation -> Program -> SessionFile -> CompileRequest
instrumentedRequest use workspace optimisation program session =
    (plainRequest workspace optimisation program){requestPlugin = use plugin [sessionPath session]}

-- | Runs the executable that the workspace's build linked, with exactly this environment.
runProgram :: Workspace -> [(String, String)] -> IO (ExitCode, String, String)
runProgram workspace = runExecutable workspace (executableIn workspace)

-- | What a run that prints these lines and exits successfully gives back: the lines, each ended by a line feed, and nothing on standard error.
printing :: [String] -> (ExitCode, String, String)
printing printed = (ExitSuccess, unlines printed, "")

-- | The environment of a run that activates the mutant with this id.
activeEnvironment :: String -> [(String, String)]
activeEnvironment mutant = [("INFECTOR_ACTIVE", mutant)]

{- | The manifest of an instrumented module of the program with these mutants and rejected candidates and without skipped regions.
The module has this name and this file of the program as its source.
-}
moduleManifest :: Workspace -> SessionFile -> Program -> Text -> FilePath -> [MutantRecord] -> [RejectedCandidate] -> IO ByteString
moduleManifest workspace session program moduleName file mutants rejected = moduleManifestSkipping workspace session program moduleName file mutants rejected []

-- | 'moduleManifest' with these skipped regions.
moduleManifestSkipping :: Workspace -> SessionFile -> Program -> Text -> FilePath -> [MutantRecord] -> [RejectedCandidate] -> [SkippedRegion] -> IO ByteString
moduleManifestSkipping = manifestFor IsolatedPlugin

-- | A second plugin can observe the rewritten program and precludes proof metadata.
type Compilation :: Type
data Compilation = IsolatedPlugin | WithObserver

manifestFor :: Compilation -> Workspace -> SessionFile -> Program -> Text -> FilePath -> [MutantRecord] -> [RejectedCandidate] -> [SkippedRegion] -> IO ByteString
manifestFor compilation workspace session program moduleName file mutants rejected skipped = do
    pairs <- case compilation of
        IsolatedPlugin -> traverse pair (expectedPairs (takeFileName (programDirectory program)) file)
        WithObserver -> pure []
    source <- ByteString.readFile (programDirectory program </> file)
    manifestOf
        workspace
        session
        moduleName
        source
        (Text.pack file)
        (withProofInputs Instrumentation{instrumentationMutants = mutants, instrumentationRejected = rejected, instrumentationSkippedRegions = skipped} (Map.fromListWith (<>) pairs))
  where
    pair :: (Text, Text, Text, Text) -> IO (MutantId, [ProofInput])
    pair (left, right, before, after) = do
        key <- either (fail . show) pure (parseMutantId left)
        peer <- either (fail . show) pure (parseMutantId right)
        pure (key, [PeerProof peer [1] [1] before after])

-- | Paired replacements at single insertion sites in the directly edited fixture programs.
expectedPairs :: FilePath -> FilePath -> [(Text, Text, Text, Text)]
expectedPairs directory file = case (directory, file) of
    ("forms", "Forms.hs") -> [("a53f2a881cdf4c78", "ecb4dd27ec644166", "%?!>0[0]uu", "%?l0[0]uu")]
    ("list-comprehensions", "Main.hs") -> [("39720e4567fcf67e", "fe0eecb5eea72356", "%?l10uu", "%?!>10uu"), ("706c80bfc419eee9", "8e5eb664da6fd9ea", "%?!<10uu", "%?g10uu"), ("a802070db096b22c", "e41f246270eef65a", "%?!>10uu", "%?l10uu")]
    ("boolean-pattern-coverage", "Main.hs") -> [("4cddde8e8b184d7d", "ba3712405ebe5962", "%?!fuu", "%?tuu")]
    ("multi-way-if", "Main.hs") -> [("461e4e11639d197e", "d08d3f7ecc4766b1", "%?g01uu", "%?!<01uu")]
    ("trace", "Traced.hs") -> [("415476189cb3cc1a", "b9d4acda44ab0560", "%?l0[0]uu", "%?!>0[0]uu")]
    ("uncovered", "MethodDispatch.hs") -> [("2bb26dca990c6454", "3d43f0e75b67c4a2", "%?<01uu", "%?!g01uu")]
    ("extended", "Monadic.hs") -> [("815428cd88bcdf34", "d14c44f2b361e7df", "%?!<01uu", "%?g01uu")]
    ("extended", "Parallel.hs") -> [("5294aa47eae8904f", "d154039fda1eff29", "%?!<10uu", "%?g10uu")]
    ("extended", "Transformed.hs") -> [("da00f05454899a4f", "f95acbe5f282a82b", "%?l0[0]uu", "%?!>0[0]uu")]
    ("uncovered", "Uncovered.hs") -> [("01174b07a179f4f5", "6ecc535633027c83", "%?l0[0]uu", "%?!>0[0]uu")]
    _ -> []

-- | The name of the module in the expected module's file, and the manifest that the encoder gives for the module's expected records.
expectedModuleManifest :: Compilation -> Workspace -> SessionFile -> Program -> ExpectedModule -> IO (String, ByteString)
expectedModuleManifest compilation workspace session program expected = do
    mutants <- traverse mutantRecord (expectedSites expected)
    rejected <- sequence (expectedRejected expected)
    (moduleName,) <$> manifestFor compilation workspace session program (Text.pack moduleName) (expectedFile expected) mutants rejected []
  where
    moduleName :: String
    moduleName = dropExtension (expectedFile expected)

-- | The id that the site's mutant has, derived the way that the manifest's encoder derives it.
siteId :: Site -> IO String
siteId site = mutantIdFor (siteVariant site) (siteOccurrence site)

-- | A new empty directory with this name below the workspace root, for one run's trace files.
traceDirectory :: Workspace -> FilePath -> IO FilePath
traceDirectory workspace name = directory <$ createDirectory directory
  where
    directory :: FilePath
    directory = workspaceRoot workspace </> ("trace-" <> name)

-- | The name and the bytes of each file in the directory, in ascending order of the names.
listing :: FilePath -> IO [(FilePath, ByteString)]
listing directory = do
    names <- sort <$> listDirectory directory
    traverse (\name -> (name,) <$> ByteString.readFile (directory </> name)) names

-- | The listing of a directory that holds an empty file named after each of these ids.
emptyFiles :: [String] -> [(FilePath, ByteString)]
emptyFiles ids = sort [(identity, ByteString.empty) | identity <- ids]

targetsOf :: Program -> [FilePath]
targetsOf program = map (programDirectory program </>) (programModules program)

-- | The path at which a build in the workspace links the program's executable.
executableIn :: Workspace -> FilePath
executableIn workspace = workspaceRoot workspace </> "program"

{- | Copies the program's directory into the workspace with @copyFixture@, and puts the mutant's replacement in place of its original in the copy of this file of the program.
The patch is @patchSpan@ on the file's text, with the record's span, original text, and replacement text.
The copy of the file holds the result as UTF-8.
A file that isn't UTF-8 or a refused patch fails the test, and the failure's message shows the refusal.
The copy's other files hold the program's bytes, and the program's own files stay as they were.
The result is the program with the copy as its directory.
-}
patchedCopy :: Workspace -> Program -> FilePath -> MutantRecord -> IO Program
patchedCopy workspace program file record = do
    directory <- copyFixture workspace (programDirectory program)
    let path = directory </> file
    bytes <- ByteString.readFile path
    source <- maybe (assertFailure (path <> " holds no UTF-8 text, so the harness can't patch it")) pure (sourceText bytes)
    patched <-
        either
            (\refusal -> assertFailure ("patchSpan refuses the mutant's replacement in " <> path <> ": " <> show refusal))
            pure
            (patchSpan source (mutantSpan record) (mutantOriginal record) (mutantReplacement record))
    ByteString.writeFile path (encodeUtf8 patched)
    pure program{programDirectory = directory}
