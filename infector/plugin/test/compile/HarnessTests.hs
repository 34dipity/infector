{- | The tests that prove the harness itself with fixtures that never meet the plugin or that hold no mutable module.
They pass whatever the plugin does with a mutable module, so a failure here means that no other result of this suite counts.
-}
module HarnessTests (harnessTests) where

import Control.Exception (IOException, try)
import Control.Monad (void, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (for_)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text qualified as Text
import Data.Traversable (for)
import Data.Version (showVersion)
import GHC (moduleNameString)
import GHC.Driver.Plugins (Plugin (driverPlugin, parsedResultAction, typeCheckResultAction), defaultPlugin)
import GHC.Unit.Module.ModSummary (ModSummary (ms_hs_hash), ms_mod_name)
import GHC.Utils.Panic (GhcException (CmdLineError, ProgramError), throwGhcExceptionIO)
import Harness.CanaryLintError (canaryLintErrorFragments)
import Harness.LibDir (compilerProcess, scriptProcess)
import Harness.LintCanary (lintCanary)
import Harness.Session (
    CompileRequest (CompileRequest, requestCoreDump, requestOptimisation, requestOutput, requestOutputDirectory, requestPlugin, requestTargets, requestUnitId),
    Diagnostic (diagnosticCode, diagnosticKind, diagnosticLocation, diagnosticText),
    Harness,
    Location (Location),
    MessageKind (ErrorMessage, InformationMessage),
    Optimisation (O0),
    Output (Executable, NoLink),
    PluginUse (WithHelper, WithPlugin, WithoutPlugin),
    compile,
    simplifiedCore,
 )
import Harness.SourceChange (SourceChange (AppendToSource, RemoveSource), changingSource)
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot, workspaceUnitId), copyFixture, runExecutable, withWorkspace)
import Infector.Protocol.Digest (Digest, digestOf, fingerprintDigest)
import Outcomes (assertCompiled, assertNotCompiled)
import PluginSessions (filesBelow, sessionPath, withPlugin, writeSessionFile)
import SwitchBuilds (buildInstrumented)
import SwitchPrograms (Program (programDirectory, programModules), activation)
import System.Directory (createDirectory, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (isAbsolute, makeRelative, searchPathSeparator, (</>))
import System.Info (fullCompilerVersion)
import System.Process (CmdSpec (RawCommand), CreateProcess (cmdspec, env), readCreateProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

harnessTests :: Harness -> TestTree
harnessTests harness =
    testGroup
        "harness"
        ( [smokeTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [canaryTest harness, typecheckProbeTest harness, driverProbeTest harness, helperOrderTest harness, copyTest]
            <> [lintCanaryTest harness optimisation | optimisation <- [minBound .. maxBound]]
            <> [ sourceChangeTest harness "removing it" RemoveSource (const Nothing)
               , sourceChangeTest harness "appending to it" (AppendToSource appended) (Just . (<> appended))
               , environmentTest harness
               , coreDumpTest harness
               , suiteCompilerTest
               ]
        )
  where
    appended :: ByteString.ByteString
    appended = Char8.pack "-- changed\n"

{- | Proves that the harness starts the GHC that built the suite, and a script runner that starts the same GHC.
The search path doesn't apply to an absolute path, and stand-ins that fail come first on the search path of both processes.
-}
suiteCompilerTest :: TestTree
suiteCompilerTest =
    testCase "starts the compiler that built the suite and its script runner, whatever the search path names" . withWorkspace $ \workspace -> do
        let script = workspaceRoot workspace </> "Version.hs"
            standIns = workspaceRoot workspace </> "stand-ins"
            version = showVersion fullCompilerVersion <> "\n"
        createDirectory standIns
        for_ ["ghc", "runghc"] $ \name -> do
            writeFile (standIns </> name) "#!/bin/sh\nexit 1\n"
            setPermissions (standIns </> name) . setOwnerExecutable True =<< getPermissions (standIns </> name)
        writeFile script "import Data.Version (showVersion)\nimport System.Info (fullCompilerVersion)\nmain :: IO ()\nmain = putStrLn (showVersion fullCompilerVersion)\n"
        environment <- getEnvironment
        let path = standIns <> [searchPathSeparator] <> fromMaybe "" (lookup "PATH" environment)
        processes <- sequence [compilerProcess ["--numeric-version"], scriptProcess script []]
        [isAbsolute executable | RawCommand executable _ <- map cmdspec processes] @?= [True, True]
        printed <- for processes $ \process -> readCreateProcess process{env = Just (("PATH", path) : filter ((/= "PATH") . fst) environment)} ""
        printed @?= [version, version]

{- | Proves that a session links an executable with the plugin registered and that the executable receives exactly the environment that a run gives it.
The session has no mutable file, and the fixture prints the value of @INFECTOR_ACTIVE@ and the number of its environment's variables.
-}

-- | Proves that a session with a Core dump writes the simplified Core of its module where 'simplifiedCore' reads it.
coreDumpTest :: Harness -> TestTree
coreDumpTest harness =
    testCase "writes the simplified Core of a module where the harness reads it" . withWorkspace $ \workspace -> do
        let request =
                CompileRequest
                    { requestOptimisation = O0
                    , requestPlugin = WithoutPlugin
                    , requestOutput = NoLink
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = [smoke]
                    , requestCoreDump = True
                    }
        result <- compile harness request
        assertCompiled result
        core <- simplifiedCore request smoke
        assertBool ("expected the fixture's string in its simplified Core, but the Core is:\n" <> Text.unpack core) (Text.pack "infector harness smoke" `Text.isInfixOf` core)
  where
    smoke :: FilePath
    smoke = "fixtures/harness/smoke/Main.hs"

environmentTest :: Harness -> TestTree
environmentTest harness =
    testCase "links a fixture with the plugin and runs it with exactly the given environment" . withWorkspace $ \workspace -> do
        let executable = workspaceRoot workspace </> "environment"
        session <- writeSessionFile workspace fixture []
        result <- compile harness (withPlugin workspace O0 [sessionPath session] [fixture </> "Main.hs"]){requestOutput = Executable executable}
        assertCompiled result
        runs <- traverse (runExecutable workspace executable) [[], [("INFECTOR_ACTIVE", "0123456789abcdef")], [("INFECTOR_ACTIVE", ""), ("OTHER", "value")]]
        runs
            @?= [ (ExitSuccess, "(Nothing,0)\n", "")
                , (ExitSuccess, "(Just \x22\&0123456789abcdef\x22,1)\n", "")
                , (ExitSuccess, "(Just \x22\x22,2)\n", "")
                ]
  where
    fixture :: FilePath
    fixture = "fixtures/harness/environment"

{- | Proves that the helper changes a source file after GHC hashed the file and before the plugin registered after the helper type-checks its module.
A probe in that plugin's place type-checks the module.
It records the digest of the source hash that GHC keeps for the module and the bytes that the file holds at that time.
The function gives the bytes that the probe must find, or nothing for a file that it can't read, from the file's original bytes.
-}
sourceChangeTest :: Harness -> String -> SourceChange -> (ByteString.ByteString -> Maybe ByteString.ByteString) -> TestTree
sourceChangeTest harness description change expected =
    testCase ("changes a module's source file after GHC hashed it and before the next plugin type-checks the module, by " <> description) . withWorkspace $ \workspace -> do
        copy <- copyFixture workspace "fixtures/plumbing"
        let source = copy </> "Mutable.hs"
        original <- ByteString.readFile source
        observed <- newIORef []
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = O0
                    , requestPlugin = WithHelper (changingSource "Mutable" change) (observing observed "Mutable" source) []
                    , requestOutput = NoLink
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = [source, copy </> "Consumer.hs"]
                    , requestCoreDump = False
                    }
        assertCompiled result
        recorded <- readIORef observed
        recorded @?= [(digestOf original, expected original)]

-- | A plugin that records, for the module with this name, the digest of its source hash and the bytes of this file when it type-checks the module.
observing :: IORef [(Digest, Maybe ByteString.ByteString)] -> String -> FilePath -> Plugin
observing observed name source =
    defaultPlugin
        { typeCheckResultAction = \_ summary env -> do
            when (moduleNameString (ms_mod_name summary) == name) . liftIO $ do
                bytes <- try @IOException (ByteString.readFile source)
                atomicModifyIORef' observed (\earlier -> ((fingerprintDigest (ms_hs_hash summary), either (const Nothing) Just bytes) : earlier, ()))
            pure env
        }

-- | Proves that a copy of a fixture holds the same files with the same bytes below its own directory, subdirectories included.
copyTest :: TestTree
copyTest =
    testCase "copies a fixture directory with its subdirectories into the workspace byte for byte" . withWorkspace $ \workspace -> do
        copy <- copyFixture workspace fixture
        copy @?= workspaceRoot workspace </> "plumbing"
        originals <- filesBelow fixture
        copies <- filesBelow copy
        map (makeRelative copy) copies @?= map (makeRelative fixture) originals
        copied <- traverse ByteString.readFile copies
        original <- traverse ByteString.readFile originals
        copied @?= original
  where
    fixture :: FilePath
    fixture = "fixtures/plumbing"

smokeTest :: Harness -> Optimisation -> TestTree
smokeTest harness optimisation =
    testCase ("compiles, links, and runs a fixture without the plugin at " <> show optimisation) . withWorkspace $ \workspace -> do
        let executable = workspaceRoot workspace </> "smoke"
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = optimisation
                    , requestPlugin = WithoutPlugin
                    , requestOutput = Executable executable
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = ["fixtures/harness/smoke/Main.hs"]
                    , requestCoreDump = False
                    }
        assertCompiled result
        run <- runExecutable workspace executable []
        run @?= (ExitSuccess, "infector harness smoke\n", "")

-- | Proves that a test sees GHC's errors as values, with their codes and locations, and that a failed compilation reads as one.
canaryTest :: Harness -> TestTree
canaryTest harness =
    testCase "captures the type error of a fixture as an error with its code and location" . withWorkspace $ \workspace -> do
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = O0
                    , requestPlugin = WithoutPlugin
                    , requestOutput = NoLink
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = [mistyped]
                    , requestCoreDump = False
                    }
        diagnostics <- assertNotCompiled result
        [(diagnosticCode diagnostic, diagnosticLocation diagnostic) | diagnostic <- diagnostics, diagnosticKind diagnostic == ErrorMessage]
            @?= [(Just "GHC-83865", Just (Location mistyped 4 12))]
  where
    mistyped :: FilePath
    mistyped = "fixtures/harness/canary/Mistyped.hs"

{- | Proves that the session's Core Lint runs, with the canary that puts @/@ in place of @+@ and keeps the @Num@ dictionary.
The session over the activation program with the canary doesn't compile.
One of its messages is an information message without a location that starts with the header of Core Lint's errors after the desugarer.
Its text shows that @/@ expects a @Fractional@ dictionary and gets a @Num@ one, in the words of the compiling GHC series.
With the canary, the smoke fixture, which holds no plus sign, compiles, so the failure needs a rewritten occurrence.
The activation program compiles in the same test with the product's plugin and its sites mutable.
-}
lintCanaryTest :: Harness -> Optimisation -> TestTree
lintCanaryTest harness optimisation =
    testCase ("fails Core Lint after the desugarer for the canary's rewrite, while the product's plugin compiles the same program, at " <> show optimisation) $ do
        diagnostics <- withWorkspace $ \workspace -> assertNotCompiled =<< compile harness (canarySession workspace (map (programDirectory activation </>) (programModules activation)))
        assertBool
            ("no information message without a location shows Core Lint's error about the dictionary, among: " <> show (map (take 80 . diagnosticText) diagnostics))
            (any dictionaryMismatch diagnostics)
        withWorkspace $ \workspace -> assertCompiled =<< compile harness (canarySession workspace ["fixtures/harness/smoke/Main.hs"])
        withWorkspace $ \workspace -> void (buildInstrumented harness workspace optimisation activation ["Arithmetic.hs"])
  where
    canarySession :: Workspace -> [FilePath] -> CompileRequest
    canarySession workspace targets =
        CompileRequest
            { requestOptimisation = optimisation
            , requestPlugin = WithPlugin lintCanary []
            , requestOutput = NoLink
            , requestOutputDirectory = workspaceOutput workspace
            , requestUnitId = workspaceUnitId workspace
            , requestTargets = targets
            , requestCoreDump = False
            }

    dictionaryMismatch :: Diagnostic -> Bool
    dictionaryMismatch diagnostic =
        diagnosticKind diagnostic == InformationMessage
            && isNothing (diagnosticLocation diagnostic)
            && "*** Core Lint errors : in result of Desugar (before optimization) ***" `isPrefixOf` diagnosticText diagnostic
            && all (`isInfixOf` diagnosticText diagnostic) canaryLintErrorFragments

{- | Proves that a plugin registered with options receives them, and that a 'GhcException' it throws while a module compiles reads as a failed compilation with the exception's message.
GHC catches such an exception inside 'GHC.load', logs it as an error without a location, and returns 'GHC.Failed'.
-}
typecheckProbeTest :: Harness -> TestTree
typecheckProbeTest harness =
    testCase "reports an exception that a plugin throws while a module compiles as a failure with its message" $ do
        diagnostics <- probe harness defaultPlugin{typeCheckResultAction = \options _ _ -> liftIO (throwGhcExceptionIO (ProgramError (received options)))}
        [(diagnosticKind diagnostic, diagnosticLocation diagnostic) | diagnostic <- diagnostics, received probeOptions `isInfixOf` diagnosticText diagnostic]
            @?= [(ErrorMessage, Nothing)]

{- | Proves the same for a 'GhcException' that escapes 'GHC.load', such as one that a plugin throws from 'driverPlugin'.
The harness turns it into a failed compilation whose last message is an error without a location.
-}
driverProbeTest :: Harness -> TestTree
driverProbeTest harness =
    testCase "reports an exception that a plugin throws before any module compiles as a failure with its message" $ do
        diagnostics <- probe harness defaultPlugin{driverPlugin = \options _ -> throwGhcExceptionIO (CmdLineError (received options))}
        [(diagnosticKind diagnostic, diagnosticLocation diagnostic) | diagnostic <- diagnostics, received probeOptions `isInfixOf` diagnosticText diagnostic]
            @?= [(ErrorMessage, Nothing)]

-- | Proves that a session with a helper plugin runs the helper's action of each phase first, and that the helper receives no options.
helperOrderTest :: Harness -> TestTree
helperOrderTest harness =
    testCase "runs a helper plugin's action of each phase before the plugin's, and gives the options to the plugin alone" . withWorkspace $ \workspace -> do
        events <- newIORef []
        result <-
            compile
                harness
                CompileRequest
                    { requestOptimisation = O0
                    , requestPlugin = WithHelper (recording events "helper") (recording events "plugin") probeOptions
                    , requestOutput = NoLink
                    , requestOutputDirectory = workspaceOutput workspace
                    , requestUnitId = workspaceUnitId workspace
                    , requestTargets = ["fixtures/harness/smoke/Main.hs"]
                    , requestCoreDump = False
                    }
        assertCompiled result
        recorded <- readIORef events
        reverse recorded
            @?= [ "helper parsed with []"
                , "plugin parsed with " <> show probeOptions
                , "helper type-checked with []"
                , "plugin type-checked with " <> show probeOptions
                ]

-- | A plugin that records, under this name, each module it parses and type-checks together with the options it receives.
recording :: IORef [String] -> String -> Plugin
recording events name =
    defaultPlugin
        { parsedResultAction = \options _ parsed -> parsed <$ record ("parsed with " <> show options)
        , typeCheckResultAction = \options _ env -> env <$ record ("type-checked with " <> show options)
        }
  where
    record :: (MonadIO m) => String -> m ()
    record event = liftIO (atomicModifyIORef' events (\earlier -> ((name <> " " <> event) : earlier, ())))

-- | Compiles the smoke fixture without linking, with the probe as the static plugin, and returns the messages of the failure that the probe causes.
probe :: Harness -> Plugin -> IO [Diagnostic]
probe harness plugin = withWorkspace $ \workspace -> do
    result <-
        compile
            harness
            CompileRequest
                { requestOptimisation = O0
                , requestPlugin = WithPlugin plugin probeOptions
                , requestOutput = NoLink
                , requestOutputDirectory = workspaceOutput workspace
                , requestUnitId = workspaceUnitId workspace
                , requestTargets = ["fixtures/harness/smoke/Main.hs"]
                , requestCoreDump = False
                }
    assertNotCompiled result

probeOptions :: [String]
probeOptions = ["first option", "second option"]

received :: [String] -> String
received options = "probe: received " <> show options
