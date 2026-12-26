{-# LANGUAGE DerivingStrategies #-}

{- | One in-process GHC session over fixture modules, with an optional static plugin and every log message captured as a value.
Sessions run one at a time, because GHC keeps process-wide state.
-}
module Harness.Session (
    Harness,
    newHarness,
    Optimisation (..),
    Output (..),
    PluginUse (..),
    CompileRequest (..),
    compile,
    compileWithCoverage,
    compileWithPackages,
    compileWithTemporaryDirectory,
    compileAgain,
    simplifiedCore,
    CompileResult (..),
    Outcome (..),
    CompiledModule (..),
    Diagnostic (..),
    MessageKind (..),
    Location (..),
) where

import Control.Concurrent.MVar (MVar, newMVar, withMVar)
import Control.Exception (evaluate, throwIO)
import Control.Monad (unless, void)
import Control.Monad.Catch (try)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as ByteString
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8Lenient)
import GHC (
    SuccessFlag (Failed, Succeeded),
    getModuleGraph,
    getSessionDynFlags,
    guessTarget,
    moduleNameString,
    runGhc,
    setSessionDynFlags,
    setTargets,
 )
import GHC.Data.FastString (unpackFS)
import GHC.Driver.Env (HscEnv (hsc_plugins))
import GHC.Driver.Monad (modifySession, pushLogHookM)
import GHC.Driver.Plugins (Plugin, PluginWithArgs (PluginWithArgs), Plugins (staticPlugins), StaticPlugin)
import GHC.Types.Error (MessageClass (MCDiagnostic, MCDump, MCFatal, MCInfo, MCInteractive, MCOutput), Severity (SevError, SevIgnore, SevWarning), isEmptyMessages)
import GHC.Types.SrcLoc (SrcSpan (RealSrcSpan, UnhelpfulSpan), noLoc, srcSpanFile, srcSpanStartCol, srcSpanStartLine, unLoc)
import GHC.Unit.Module.Graph (mgModSummaries)
import GHC.Unit.Module.Location (ml_hs_file)
import GHC.Unit.Module.ModSummary (ModSummary (ms_location), msHiFilePath, ms_mod_name)
import GHC.Utils.Logger (LogAction, LogFlags (log_default_user_context))
import GHC.Utils.Outputable (defaultSDocContext, ppr, renderWithContext)
import GHC.Utils.Panic (GhcException)
import Harness.CommandLineFlags (parseCommandLineFlags)
import Harness.LibDir (checkedLibDir)
import Harness.Refusal (HarnessRefusal (MissingFixtures, UnusableFlags))
import Harness.StaticPlugins (loadTargets, staticPlugin)
import System.Directory (doesDirectoryExist, getCurrentDirectory)
import System.FilePath (replaceExtension, (</>))

-- | The checked library directory of the GHC that compiled this suite, and the lock that keeps sessions apart.
type Harness :: Type
data Harness = Harness
    { harnessLibDir :: FilePath
    , harnessLock :: MVar ()
    }

{- | Throws a 'HarnessRefusal' when the recorded library directory doesn't belong to the linked @ghc@ library.
It also throws one when the working directory isn't the plugin package directory, against which every fixture path is relative.
-}
newHarness :: IO Harness
newHarness = do
    directory <- getCurrentDirectory
    hasFixtures <- doesDirectoryExist "fixtures"
    unless hasFixtures (throwIO (MissingFixtures directory))
    Harness <$> checkedLibDir <*> newMVar ()

type Optimisation :: Type
data Optimisation = O0 | O1
    deriving stock (Bounded, Enum, Eq, Show)

-- | What the session writes besides interface files: object files alone, or also an executable linked at this path.
type Output :: Type
data Output = NoLink | Executable FilePath
    deriving stock (Eq, Show)

type PluginUse :: Type
data PluginUse
    = WithoutPlugin
    | -- | The plugin, registered as GHC's only static plugin, with these options.
      WithPlugin Plugin [String]
    | {- | A helper plugin without options, and then the plugin with these options, registered as GHC's static plugins in that order.
      GHC runs the helper's action of each phase before the plugin's.
      -}
      WithHelper Plugin Plugin [String]

type CompileRequest :: Type
data CompileRequest = CompileRequest
    { requestOptimisation :: Optimisation
    , requestPlugin :: PluginUse
    , requestOutput :: Output
    , requestOutputDirectory :: FilePath
    -- ^ An absolute directory that no other session uses, except a later session through 'compileAgain'.
    , requestUnitId :: String
    -- ^ A unit id that no other session of this process uses, except a later session through 'compileAgain'.
    , requestTargets :: [FilePath]
    -- ^ The fixture source files, each the only way for GHC to find its module.
    , requestCoreDump :: Bool
    -- ^ Whether GHC writes the simplified Core of each module to a file in the output directory, which 'simplifiedCore' reads.
    }

type CompileResult :: Type
data CompileResult = CompileResult
    { resultOutcome :: Outcome
    , resultModules :: [CompiledModule]
    -- ^ The modules of the session's module graph, which is empty when the compilation threw.
    }
    deriving stock (Show)

{- | Whether every target compiled, with every message that GHC logged.
A 'GhcException' that escapes 'load' counts as a failure whose last message is an 'ErrorMessage' with the rendered exception, which is what GHC logs for one that it catches while a module compiles.
-}
type Outcome :: Type
data Outcome = Compiled [Diagnostic] | NotCompiled [Diagnostic]
    deriving stock (Eq, Show)

type CompiledModule :: Type
data CompiledModule = CompiledModule
    { compiledName :: String
    , compiledSource :: Maybe FilePath
    -- ^ The module's source path as GHC holds it in @ml_hs_file@.
    , compiledInterface :: FilePath
    -- ^ The module's interface path, @ml_hi_file@.
    }
    deriving stock (Eq, Show)

type Diagnostic :: Type
data Diagnostic = Diagnostic
    { diagnosticKind :: MessageKind
    , diagnosticCode :: Maybe String
    -- ^ The diagnostic's code, such as @GHC-83865@.
    , diagnosticLocation :: Maybe Location
    , diagnosticText :: String
    }
    deriving stock (Eq, Show)

type MessageKind :: Type
data MessageKind = ErrorMessage | WarningMessage | FatalMessage | InformationMessage | OtherMessage
    deriving stock (Bounded, Enum, Eq, Show)

-- | The file and the 1-based line and column where a message's span starts.
type Location :: Type
data Location = Location
    { locationFile :: FilePath
    , locationLine :: Int
    , locationColumn :: Int
    }
    deriving stock (Eq, Show)

{- | Compiles the targets in a fresh GHC session with Core, STG, and Cmm Lint, the base package alone, and an empty search path.
Throws a 'HarnessRefusal' when GHC doesn't accept every flag cleanly.
-}
compile :: Harness -> CompileRequest -> IO CompileResult
compile = compileWithFlags []

-- | Compile with source coverage and write each module's mix file below the given directory.
compileWithCoverage :: Harness -> FilePath -> CompileRequest -> IO CompileResult
compileWithCoverage harness directory = compileWithFlags ["-fhpc", "-hpcdir", directory] harness

-- | Compile with these packages exposed beside the base package.
compileWithPackages :: [String] -> Harness -> CompileRequest -> IO CompileResult
compileWithPackages packages = compileWithFlags (concatMap (\package -> ["-package", package]) packages)

-- | Compile with this existing directory as the place of GHC's temporary files.
compileWithTemporaryDirectory :: FilePath -> Harness -> CompileRequest -> IO CompileResult
compileWithTemporaryDirectory directory = compileWithFlags ["-tmpdir", directory]

compileWithFlags :: [String] -> Harness -> CompileRequest -> IO CompileResult
compileWithFlags extraFlags harness request = withMVar (harnessLock harness) $ \() -> do
    captured <- newIORef []
    (loaded, modules) <- runGhc (Just (harnessLibDir harness)) $ do
        pushLogHookM (const (captureInto captured))
        initial <- getSessionDynFlags
        (flags, leftovers, warnings) <- parseCommandLineFlags initial (map noLoc (sessionFlags request <> extraFlags))
        unless (null leftovers && isEmptyMessages warnings) $
            liftIO (throwIO (UnusableFlags (map unLoc leftovers) (renderWithContext defaultSDocContext (ppr warnings))))
        void (setSessionDynFlags flags)
        modifySession $ \env -> env{hsc_plugins = (hsc_plugins env){staticPlugins = staticPluginsOf (requestPlugin request)}}
        setTargets =<< traverse (\path -> guessTarget path Nothing Nothing) (requestTargets request)
        loaded <- try @_ @GhcException loadTargets
        graph <- getModuleGraph
        pure (loaded, map compiledModule (mgModSummaries graph))
    diagnostics <- reverse <$> readIORef captured
    pure CompileResult{resultOutcome = outcomeOf loaded diagnostics, resultModules = modules}

{- | Compiles the request's targets in a fresh GHC session over the output directory and the unit id of one earlier session, as 'compile' does otherwise.
GHC's recompilation check then reads what the earlier session wrote there, and it skips each module that it finds up to date.
The earlier session ran with this output directory and this unit id, and no other session used them since.
-}
compileAgain :: Harness -> CompileRequest -> IO CompileResult
compileAgain = compile

-- | GHC's static plugins for a session, in the order in which GHC runs their actions.
staticPluginsOf :: PluginUse -> [StaticPlugin]
staticPluginsOf use =
    [ staticPlugin argued
    | argued <- case use of
        WithoutPlugin -> []
        WithPlugin plugin options -> [PluginWithArgs plugin options]
        WithHelper helper plugin options -> [PluginWithArgs helper [], PluginWithArgs plugin options]
    ]

sessionFlags :: CompileRequest -> [String]
sessionFlags request =
    [ case requestOptimisation request of
        O0 -> "-O0"
        O1 -> "-O1"
    , "-dcore-lint"
    , "-dstg-lint"
    , "-dcmm-lint"
    , "-hide-all-packages"
    , "-package"
    , "base"
    , "-this-unit-id"
    , requestUnitId request
    , "-outputdir"
    , requestOutputDirectory request
    , "-i"
    ]
        <> case requestOutput request of
            NoLink -> ["-no-link"]
            Executable path -> ["-o", path]
        <> [flag | requestCoreDump request, flag <- ["-ddump-simpl", "-ddump-to-file"]]

{- | The simplified Core of the module of this target that a session with 'requestCoreDump' wrote.
The target must be a path relative to the plugin package directory, because GHC writes the file below the output directory at the target's own relative path.
-}
simplifiedCore :: CompileRequest -> FilePath -> IO Text
simplifiedCore request target = decodeUtf8Lenient <$> ByteString.readFile (requestOutputDirectory request </> replaceExtension target "dump-simpl")

outcomeOf :: Either GhcException SuccessFlag -> [Diagnostic] -> Outcome
outcomeOf loaded diagnostics = case loaded of
    Right Succeeded -> Compiled diagnostics
    Right Failed -> NotCompiled diagnostics
    Left exception -> NotCompiled (diagnostics <> [Diagnostic ErrorMessage Nothing Nothing (show exception)])

compiledModule :: ModSummary -> CompiledModule
compiledModule summary =
    CompiledModule
        { compiledName = moduleNameString (ms_mod_name summary)
        , compiledSource = ml_hs_file (ms_location summary)
        , compiledInterface = msHiFilePath summary
        }

-- | Replaces GHC's whole log action, so that no message reaches the standard streams.
captureInto :: IORef [Diagnostic] -> LogAction
captureInto captured flags messageClass site document = do
    let render = renderWithContext (log_default_user_context flags)
        (kind, code) = case messageClass of
            MCDiagnostic severity _ given ->
                ( case severity of
                    SevError -> ErrorMessage
                    SevWarning -> WarningMessage
                    SevIgnore -> OtherMessage
                , render . ppr <$> given
                )
            MCFatal -> (FatalMessage, Nothing)
            MCInfo -> (InformationMessage, Nothing)
            MCOutput -> (OtherMessage, Nothing)
            MCDump -> (OtherMessage, Nothing)
            MCInteractive -> (OtherMessage, Nothing)
        location = case site of
            RealSrcSpan real _ -> Just (Location (unpackFS (srcSpanFile real)) (srcSpanStartLine real) (srcSpanStartCol real))
            UnhelpfulSpan _ -> Nothing
    text <- evaluate (render document)
    void (evaluate (length text))
    atomicModifyIORef' captured (\earlier -> (Diagnostic kind code location text : earlier, ()))
