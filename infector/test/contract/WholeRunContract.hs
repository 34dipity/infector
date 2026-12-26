{-# LANGUAGE OverloadedStrings #-}

{- | Whole runs of @infector run@ through the executable, on a simulated project in a fresh temporary tree.
Each run starts through 'runInfector', the one helper that may start @infector run@.

The test computes what cabal would leave, and a stand-in for each suite sits at the plan's @bin-file@.
The plan and the manifests take the session's digest and the sources' hashes from the per-test tree through the protocol library.
A @cabal@ stand-in on the run's search path copies that prepared tree below @--builddir@.
Before that, it replays the preconditions that the model world checks for cabal, and it calls the real wrapper for each suite in the package's directory.
It changes the environment as cabal does: it adds a variable, prepends a segment to the search path, and removes a variable.
The suite stand-ins act by @INFECTOR_ACTIVE@, record each value that they get, and check the replayed environment.
They also note when each run starts and ends, so a test can count the runs at once.

Every stand-in is a @#!/bin/sh@ script, keeps the search path that it got, and uses a fixed one for its own tools.
It gives its verdict by its exit status alone.
It never prints its environment, and it writes only the values of @INFECTOR_ACTIVE@ and @INFECTOR_TRACE@, to files outside the project.
A check that fails exits with its own status, which the run's standard error then names through infector's failure line.
The synthetic search path holds only directories of the per-test root, and no system directory.
Expectation files, which may hold markers, sit outside the project.
-}
module WholeRunContract (
    wholeRunTests,
    Project (..),
    withProject,
    Scenario (..),
    prepare,
    standardScenario,
    campaignArguments,
    layoutPath,
    layoutSource,
    suiteRecord,
    digitsOf,
    describeEnd,
    endsWith,
    completesWithReport,
    reportIs,
    reportWith,
    journalMutants,
    stopCampaignAt,
    writeScript,
    logOf,
    parallelScenario,
    Held (heldStarted),
    heldCampaign,
    pipesOf,
    openParallel,
    runEvents,
) where

import Control.Exception (bracket, onException, try)
import Control.Monad (filterM, unless, when)
import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (for_, traverse_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Kind (Type)
import Data.List (delete, intercalate, nubBy, partition, sort, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Version (showVersion)
import ExactEnvironment (Interruptible (interruptibleDrain, interruptibleError, interruptibleProcess), Run (runExitCode, runStandardError, runStandardOutput), StartingSignals (DefaultSignals), runExactly)
import Foreign.C.Error (Errno (Errno), eAGAIN, eWOULDBLOCK)
import Foreign.Marshal.Alloc (allocaBytes)
import GHC.IO.Exception (IOException (ioe_errno))
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CampaignFailure (CampaignFailure (BaselineFailedIn, BuildFailedWithStatus, CabalDidNotStart, CabalKilledBy, CaptureFailed, PluginProvisionFailed))
import Infector.Core.CampaignProgram (GitCommit (GitCommit), Step (MakeDirectories, ReadChangedLines, ReadProjectCompiler, ResolveReportDestination), abortLine)
import Infector.Core.CommandLine (Grouping (MeasureIndividually), JournalUse (ReuseJournal), PluginLocation (PluginLocation), ReportRequest (JsonReport), RunOptions (RunOptions), RunSettings (RunSettings), UsageError (ConflictingReportDestination, NoCommand, UnknownCommand), replayCommandUnder, runSuites)
import Infector.Core.EnvironmentChange (SearchPathItem (AddedSegment, InheritedValue), VariableChange (ComposedOf, Removed, SetTo), composition)
import Infector.Core.ExitStatus (ExitStatus)
import Infector.Core.InertText (steersTerminal)
import Infector.Core.Pipeline (RunOutcome (CampaignStopped, UsageFailed), outcomeExit, standardErrorBytes)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith))
import Infector.Core.Report (Report (Report), ReportedMutant (ReportedMutant), SuiteRecord (SuiteRecord), encodeReportWithSources, summaryLine)
import Infector.Core.Result (MutantStatus (Killed, NotActivated, NotReached, Survived), summarize)
import Infector.Core.Workspace (JournalLine (JournalEntry), JournalRecord (recordMutant), decodeJournal)
import Infector.Protocol.Digest (digestOf, fingerprintOf)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented),
    MutantRecord (MutantRecord),
    PluginIdentity (PluginIdentity),
    SourceFile (SourceFile),
    encodeManifest,
    mutantRecordId,
 )
import Infector.Protocol.MutantIdentity (SourcePath, parseMutantId, parseOperatorId, parseSourcePath, renderMutantId, sourceSpan)
import Infector.Protocol.Path (parseAbsolutePath)
import Infector.Protocol.Session (encodeSession, requireModuleOption, session, sessionDigest, sessionFileName)
import Infector.Protocol.SourceText (sourceText)
import InfectorRun (deepEnough, runInfector, runInfectorInterruptible, runInfectorReadingError, runInfectorWithBrokenError)
import InterpreterTree (expectedBytes)
import PackageInfo_infector (version)
import StandInPipes (StandInPipes (pipesAlive, pipesReleased), awaited, endedWithin, startedWithin, withStandInPipes)
import System.Directory (canonicalizePath, createDirectoryIfMissing, createDirectoryLink, createFileLink, doesDirectoryExist, doesFileExist, doesPathExist, getPermissions, listDirectory, pathIsSymbolicLink, renameFile, setOwnerExecutable, setPermissions)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeDirectory, (</>))
import System.IO (Handle, hIsEOF)
import System.IO.Temp (withSystemTempDirectory)
import System.Info (fullCompilerVersion, os)
import System.Posix.IO (OpenFileFlags (cloexec, nonBlock), OpenMode (ReadOnly), closeFd, defaultFileFlags, fdReadBuf, openFd)
import System.Posix.Signals (sigKILL, signalProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

wholeRunTests :: FilePath -> TestTree
wholeRunTests infector =
    testGroup
        "whole runs of infector run"
        [ testCase "refuses a working directory less than two levels below the per-test root, as given or after its links" depthCheck
        , testCase "passes the explicit plugin registration to the shell when replaying a mutant" $
            checkReplayArguments [] "workspace/driver's $db" "infector-plugin-0-inplace"
        , testCase "replays control characters and undecodable path bytes on one printable line" $
            checkReplayArguments [] "driver\t\x1b\&-\xDCFF\n\n" "unit\x202e\&\n"
        , testCase "replays two suites whose names hold a zero-width space, each under its own name" $
            checkReplayArguments ["layout:test:first\x200b", "layout:test:second\x200b"] "driver" "infector-plugin-0-inplace"
        , testCase "acts as the command-line tool for an empty INFECTOR_CAPTURE_DIR and ends an empty command line with the usage error, the usage text, and the status 64, making nothing" (emptyCommandLine infector)
        , testCase "keeps CLI and wrapper behavior for guard arguments without a control socket" (guardArgumentsWithoutSocket infector)
        , testCase "prints requested help to stdout before looking for Cabal or a project" $
            withProject $ \project -> do
                let check arguments = do
                        run <- runInfector infector (projectRoot project) (projectDirectory project) arguments [("PATH", "/nonexistent")]
                        runExitCode run @?= ExitSuccess
                        runStandardError run @?= ""
                        assertBool "help lists the supported operations" (all (`ByteString.isInfixOf` runStandardOutput run) ["infector run", "--mutant", "--since", "--report", "--help"])
                mapM_ check [["--help"], ["-h"], ["help"], ["help", "run"], ["run", "--help"], ["run", "--mutant", "invalid", "-h"]]
                doesPathExist (projectDirectory project </> "dist-infector") >>= (@?= False)
        , testCase "prints the version of the package to stdout before looking for Cabal or a project" $
            withProject $ \project -> do
                run <- runInfector infector (projectRoot project) (projectDirectory project) ["--version"] [("PATH", "/nonexistent")]
                (runExitCode run, runStandardOutput run, runStandardError run) @?= (ExitSuccess, Char8.pack ("infector " <> showVersion version <> "\n"), "")
                doesPathExist (projectDirectory project </> "dist-infector") >>= (@?= False)
        , testCase "ends a usage error with the status 64 also when its standard error can't be written" (brokenStandardError infector)
        , testCase "reports a killed, a survived, and a not-reached mutant with the status 1, the suite's record, and cabal's output on standard error" (oneSuite infector)
        , testCase "decides not-activated across two suites, never starts the second suite after a kill, and never gives a suite a mutant outside its reach" (twoSuites infector)
        , testCase "leaves no inherited value or removed value in any file below dist-infector, in the report, or on either stream, and finds cabal's added value" (noLeak infector)
        , testCase "writes each line to standard error while the next suite still runs, which waits until the test has read the line" (streamedProgress infector)
        , testCase "ends a campaign with its report and its status also when its standard error can't be written" (closedStandardError infector)
        , testCase "names the build of the bundled plugin on standard error before the build starts, which waits for as long as the test takes to read the line" (pluginBuildLine infector)
        , testCase "selects mutants by a diff with a byte beyond ASCII under LANG=C and completes the campaign" (nonAsciiDiff infector)
        , testCase "writes nothing of the standard error of cabal path, git, ghc --info, and ghc-pkg when each ends with 0, also beyond what a pipe holds" (quietHelpers infector)
        , testCase "writes the report to dist-infector/report.json in a project without a workspace" (reportInWorkspace infector)
        , testCase "completes a campaign whose one report is a Stryker report in the dist-infector of a project without a workspace" (strykerReportInWorkspace infector)
        , testGroup
            "failures"
            [ testCase "ends a build that failed with the status 4" (cabalEnds infector "1" (ExitFailure 4) (BuildFailedWithStatus 1))
            , testCase "ends a cabal that died of a signal with the status 5" (cabalEnds infector "kill" (ExitFailure 5) (CabalKilledBy 9))
            , testCase "ends a failure marker beside cabal's status 0 with the status 5" (failureMarker infector)
            , testCase "ends a run without cabal on the search path with the status 5" (cabalMissing infector)
            , testCase "ends a report destination in a missing directory with the status 5 before the dry run of a project file makes the workspace" (missingReportDirectory infector)
            , testCase "makes no dist-infector where a Stryker destination lies in it and the directory of a native one is missing" (nothingMadeAfterRefusal ["stryker=dist-infector/report.json", "json=missing/report.json"] "missing/report.json" infector)
            , testCase "ends a destination spelled through .. into dist-infector with the status 5 beside one directly in it, and makes nothing" (nothingMadeAfterRefusal ["json=dist-infector/a.json", "stryker=src/../dist-infector/b.json"] "src/../dist-infector/b.json" infector)
            , testCase "ends two spellings of one file in dist-infector with the status 5 of the spelling through .., in place of the usage error" (nothingMadeAfterRefusal ["json=dist-infector/b.json", "stryker=src/../dist-infector/b.json"] "src/../dist-infector/b.json" infector)
            , testCase "ends a destination that crosses dist-infector through .. with the status 5 beside one directly in it, and makes nothing" (nothingMadeAfterRefusal ["json=dist-infector/a.json", "stryker=dist-infector/../r.json"] "dist-infector/../r.json" infector)
            , testCase "leaves an empty dist-infector where both formats name one file directly in it, and ends with the usage error" (emptyWorkspaceAfterConflict infector)
            , testCase "relays the end of a failed plugin build's standard error, which is more than a pipe holds, before the provision's line" (failedPluginBuild infector)
            , testCase "relays the standard error of a failed cabal path before the fixed line of the compiler" (failedCabalPath infector)
            , testCase "relays the standard error of a failed git diff under --since before the fixed line of the changes" (failedGitDiff infector)
            , testCase "ends a git diff whose hunk header holds a negative count with the fixed line of the changes and the status 5" (negativeHunkCount infector)
            , testCase "relays the standard error of a failed ghc --info and of a failed ghc-pkg before the line of the registration" (failedRegistrationHelpers infector)
            , testCase "ends a failed baseline with the status 3, naming its output files, which hold the suite's output" (failedBaseline infector)
            , testCase "counts a suite that died of a signal in a witnessed mutant's run as killing the mutant" (killedBySignal infector)
            , testCase "ends a run whose dist-infector is a regular file with the fixed line of the workspace's directories and the status 5" (workspaceOnFile infector)
            ]
        , testCase "gives cabal the canonical root, build directory, and wrapper after a start through links and beside another PWD, and the first entry of a repeated name" (processState infector)
        , testCase "removes the first run's directory in a second run with --fresh and leaves an entry that's no run" (secondRun infector)
        , testCase "ends the suite's group after SIGKILL to infector alone and repeats only the interrupted mutant once" (killedCampaign infector)
        , testGroup
            "--jobs"
            [ testCase "runs two mutants of one suite at once and never three for as long as the test holds them, replaces a finished run while the first still waits, and keeps the serial report, the journal, and each run's files" (parallelRuns infector)
            , testCase "runs the mutants of a suite whose concurrent baselines interfere one at a time after the concurrent check" (interferingBaselines infector)
            ]
        ]

checkReplayArguments :: [Text] -> FilePath -> Text -> Assertion
checkReplayArguments suites database unit = withSystemTempDirectory "infector-replay" $ \directory -> do
    let identifier :: Text
        identifier = "3675ea67442a428a"
        options = RunOptions (Just (PluginLocation database (UnitId unit))) Nothing (Just "eligibility") (Just "HEAD") [JsonReport "first.json"]
        settings = (RunSettings MeasureIndividually ReuseJournal 1){runSuites = Set.fromList suites}
        arguments = ["run", "--mutate-package", "eligibility"] <> concat [["--suite", Text.unpack suite] | suite <- suites] <> ["--mutant", Text.unpack identifier, "--plugin-package-db", database, "--plugin-unit-id", Text.unpack unit]
        environment :: [(String, String)]
        environment = [("PATH", directory <> ":/bin")]
        writeArguments :: String
        writeArguments = "printf '%s\\000' \"$@\""
    mutant <- either (assertFailure . show) pure (parseMutantId identifier)
    let command = Text.unpack (replayCommandUnder settings options mutant)
    assertBool "the shell command fits on one printable line" (not (any steersTerminal command))
    writeScript (directory </> "infector") [writeArguments]
    expected <- runExactly (directory </> "infector") directory (arguments <> ["--report", "json=replayed.json"]) environment
    replayed <- runExactly "/bin/sh" directory ["-c", command <> " --report json=replayed.json"] environment
    runExitCode expected @?= ExitSuccess
    runExitCode replayed @?= ExitSuccess
    runStandardOutput replayed @?= runStandardOutput expected

-- | The pure check of the working directory's depth, with the cases that it must refuse.
depthCheck :: Assertion
depthCheck =
    [deepEnough "/r" path | path <- ["/r/a/b", "/r/a/b/c", "/r/a", "/r", "/other/a/b", "/r/a/../b", "/r/./a", "/r//a", "/ra/b/c"]]
        @?= [True, True, False, False, False, False, False, False, False]

-- | The places of one whole run below a fresh temporary root.
type Project :: Type
data Project = Project
    { projectRoot :: FilePath
    -- ^ The per-test root in its physical spelling.
    , projectDirectory :: FilePath
    -- ^ The project, two levels below the root, and the run's working directory.
    , projectExpect :: FilePath
    -- ^ The expectation files of the stand-ins, outside the project.
    , projectPrepared :: FilePath
    -- ^ The tree that the cabal stand-in copies below @--builddir@.
    , projectBin :: FilePath
    -- ^ The directory of the cabal stand-in, first on the run's search path.
    , projectLogs :: FilePath
    -- ^ The directory of the suites' logs of @INFECTOR_ACTIVE@.
    , projectReport :: FilePath
    }

-- | Runs an action with the places of a fresh tree, made but empty.
withProject :: (Project -> IO a) -> IO a
withProject action =
    withSystemTempDirectory "infector-whole-run" $ \temporary -> do
        root <- canonicalizePath temporary
        let project =
                Project
                    { projectRoot = root
                    , projectDirectory = root </> "work" </> "layout"
                    , projectExpect = root </> "expect"
                    , projectPrepared = root </> "prepared"
                    , projectBin = root </> "bin"
                    , projectLogs = root </> "logs"
                    , projectReport = root </> "out" </> "report.json"
                    }
        traverse_ (createDirectoryIfMissing True) [projectDirectory project </> "src", projectDirectory project </> "test", projectExpect project, projectPrepared project, projectBin project, projectLogs project, takeDirectory (projectReport project)]
        action project

{- | What one suite of the scenario does: its name and its acts.
An act takes a value of @INFECTOR_ACTIVE@ or @baseline@, an exit status or the word that makes the suite end by a signal, and the names that it traces.
With status @alone@ the two isolated baselines pass.
Of the next two baselines, one waits for the other to write a line and then fails.
-}
type SuiteActs :: Type
data SuiteActs = SuiteActs Text [(String, String, [String])]

-- | One whole run's scenario.
type Scenario :: Type
data Scenario = Scenario
    { scenarioSuites :: [SuiteActs]
    , scenarioMutants :: [MutantRecord]
    -- ^ The mutants of @src/Layout.hs@ in its manifest.
    , scenarioCabalEnding :: String
    -- ^ How the cabal stand-in ends: an exit status, or the word that makes it end by a signal of its own.
    , scenarioNoise :: Bool
    -- ^ Whether the cabal stand-in writes a mebibyte to each of its output streams.
    , scenarioMarker :: Bool
    -- ^ Whether the cabal stand-in calls the wrapper without the salt, so the wrapper leaves a failure marker.
    , scenarioEnvironment :: [(String, String)]
    -- ^ The environment of infector, which may repeat a name.
    }

-- | The value of the variable that the cabal stand-in adds, which a positive control looks for in the report.
addedValue :: FilePath
addedValue = "/work/contract-control-added"

-- | The segment that the cabal stand-in puts in front of the search path.
addedSegment :: FilePath
addedSegment = "/work/contract-control-segment"

-- | The variable that the cabal stand-in adds, and the one that it removes.
addedName, removedName :: String
addedName = "HASKELL_DIST_DIR"
removedName = "OLD_SETTING"

-- | The environment of an ordinary run: the stand-in's directory first on the search path, and a variable for cabal to remove.
plainEnvironment :: Project -> [(String, String)]
plainEnvironment project =
    [ ("PATH", projectBin project)
    , ("HOME", "/work/home")
    , (removedName, "1")
    , ("LAYOUT_TITLE", "\201lan")
    ]

-- | The suite's executable at the plan's @bin-file@.
suiteExecutable :: Project -> Text -> FilePath
suiteExecutable project name = projectDirectory project </> "dist-infector/build" </> Text.unpack name </> Text.unpack name

-- | The suite's executable as the real cabal spells it when it starts the suite: the package's directory, @/./@, and the rest.
spelledExecutable :: Project -> Text -> FilePath
spelledExecutable project name = projectDirectory project </> "./dist-infector/build" </> Text.unpack name </> Text.unpack name

-- | The source of the one mutable module.
layoutSource :: ByteString
layoutSource = "module Layout where\n\nadd :: Int -> Int\nadd x = x + 1\n\nsub :: Int -> Int\nsub x = x + 2\n\nmul :: Int -> Int\nmul x = x + 3\n\nneg :: Int -> Int\nneg x = x + 4\n"

layoutPath :: IO SourcePath
layoutPath = either (assertFailure . show) pure (parseSourcePath "src/Layout.hs")

{- | Four mutants of @src/Layout.hs@, one at the plus sign of each line that adds.
The Stryker report needs each span to hold the mutant's original text.
-}
fourMutants :: IO [MutantRecord]
fourMutants = do
    operator <- either (assertFailure . show) pure (parseOperatorId "arithmetic-operator")
    spans <- traverse (\line -> either (assertFailure . show) pure (sourceSpan line 11 line 12)) [4, 7, 10, 13]
    pure [MutantRecord operator "plus-to-minus" siteSpan "+" "-" ("add" :| []) 1 Nothing | siteSpan <- spans]

-- | The digits of a mutant's id, as a suite traces it and as @INFECTOR_ACTIVE@ names it.
digitsOf :: SourcePath -> MutantRecord -> String
digitsOf path record = Text.unpack (renderMutantId (mutantRecordId path record))

-- | A shell word that holds this text as it stands.
quoted :: String -> String
quoted text = "'" <> concatMap (\character -> if character == '\'' then "'\\''" else [character]) text <> "'"

-- | Writes an executable shell script with these lines after its first.
writeScript :: FilePath -> [String] -> IO ()
writeScript path body = do
    createDirectoryIfMissing True (takeDirectory path)
    ByteString.writeFile path (encodeUtf8 (Text.pack (unlines ("#!/bin/sh" : body))))
    permissions <- getPermissions path
    setPermissions path (setOwnerExecutable True permissions)

-- | Writes a text file of expectations.
writeExpectation :: Project -> FilePath -> String -> IO ()
writeExpectation project name text = ByteString.writeFile (projectExpect project </> name) (encodeUtf8 (Text.pack text))

{- | Prepares the project, the expectation files, the prepared tree, and the stand-ins of a scenario.
It gives the session's bytes, which the cabal stand-in expects in the session file.
-}
prepare :: FilePath -> Project -> Scenario -> IO ByteString
prepare infector project scenario = do
    let directory = projectDirectory project
        names = [name | SuiteActs name _ <- scenarioSuites scenario]
    ByteString.writeFile (directory </> "layout.cabal") (description names)
    ByteString.writeFile (directory </> "src" </> "Layout.hs") layoutSource
    ByteString.writeFile (directory </> "test" </> "Main.hs") "main :: IO ()\nmain = pure ()\n"
    rootPath <- maybe (assertFailure "expected an absolute project") pure (parseAbsolutePath (Text.pack directory))
    layoutFile <- maybe (assertFailure "expected an absolute source") pure (parseAbsolutePath (Text.pack (directory </> "src" </> "Layout.hs")))
    sessionBytes <- either (assertFailure . show) (pure . encodeSession) (session rootPath (Set.singleton layoutFile))
    wrapper <- canonicalizePath infector
    path <- layoutPath
    let digest = sessionDigest sessionBytes
        sessionFile = directory </> "dist-infector/infector/sessions" </> sessionFileName digest
        manifest =
            Manifest
                { manifestPlugin = PluginIdentity "0" (digestOf "plugin build")
                , manifestSession = digest
                , manifestUnit = "layout-0-inplace"
                , manifestModule = "Layout"
                , manifestSource = SourceFile path (digestOf layoutSource)
                , manifestOutcome = Instrumented (Instrumentation (scenarioMutants scenario) [] [])
                }
        snapshot = nubBy (\(left, _) (right, _) -> left == right) [entry | entry@(name, _) <- scenarioEnvironment scenario, take 9 name /= "INFECTOR_"]
    let projectVersion :: String
        cabalVersion :: Text
        (projectVersion, cabalVersion) = if showVersion fullCompilerVersion == "9.14.1" then ("9.14.2", "3.18.2.0") else ("9.14.1", "3.16.1.0")
        compilerId = Text.pack ("ghc-" <> projectVersion)
        sharedName = "libHSinfector-contract-ghc" <> projectVersion <> if os == "darwin" then ".dylib" else ".so"
        shared = projectBin project </> sharedName
    writeFile shared ""
    writeExpectation project "registered-plugin" (unlines ["name: infector-plugin", "version: 0", "id: infector-plugin-0-inplace", "key: infector-plugin-0-inplace", "dynamic-library-dirs: " <> show (projectBin project), "hs-libraries: HSinfector-contract"])
    writeScript (projectBin project </> "ghc-pkg") ["[ \"$#\" -eq 6 ] && [ \"$1\" = --no-user-package-db ] && [ \"$2\" = --package-db=/work/db ] && [ \"$3\" = --ipid ] && [ \"$4\" = --expand-pkgroot ] && [ \"$5\" = describe ] && [ \"$6\" = infector-plugin-0-inplace ] || exit 1", "exec /bin/cat " <> quoted (projectExpect project </> "registered-plugin")]
    writeExpectation project "arguments" . unlines $
        [ "test"
        , "all"
        , "--builddir=" <> directory </> "dist-infector"
        , "--ghc-option=-fplugin-library=" <> intercalate ";" [shared, "infector-plugin-0-inplace", "Infector.Plugin", show [requireModuleOption, sessionFile]]
        , "--ghc-option=-fplugin-opt=Infector.Plugin:" <> sessionFile
        , "--ghc-option=-fplugin-trustworthy"
        , "--test-wrapper=" <> wrapper
        , "--test-show-details=direct"
        , "--project-dir=."
        ]
    ByteString.writeFile (projectExpect project </> "session") sessionBytes
    writeExpectation project "environment" (intercalate "\n" (sort [name <> "=" <> value | (name, value) <- snapshot, name `notElem` ["PWD", "SHLVL", "_"]]))
    traverse_ (writeExpectation project "pwd") (lookup "PWD" snapshot)
    writeExpectation project "root" directory
    writeExpectation project "per-test-root" (projectRoot project)
    writeExpectation project "runs" (directory </> "dist-infector/infector/runs")
    writeExpectation project "added-value" addedValue
    writeExpectation project "added-segment" addedSegment
    writeExpectation project "ending" (scenarioCabalEnding scenario)
    writeExpectation project "suites" (unlines [suiteExecutable project name <> " --hide-successes --log=" <> projectLogs project </> Text.unpack name <> ".log" | name <- names])
    when (scenarioNoise scenario) (writeExpectation project "noise" "")
    when (scenarioMarker scenario) (writeExpectation project "marker" "")
    traverse_ (createDirectoryIfMissing True) [projectPrepared project </> "cache", projectPrepared project </> "build" </> "layout-0" </> "build"]
    ByteString.writeFile (projectPrepared project </> "cache" </> "plan.json") (plan compilerId project names)
    let interface = "build" </> "layout-0" </> "build" </> "Layout.hi"
        sidecar = interface <> ".infector.json"
        absolute = directory </> "dist-infector" </> sidecar
        encoded = encodeManifest manifest
        response = show (Nothing :: Maybe String, [(absolute, show (fingerprintOf encoded))])
    ByteString.writeFile (projectPrepared project </> sidecar) encoded
    writeFile (projectPrepared project </> interface) response
    let settings = [("LibDir", projectRoot project </> "lib"), ("Project version", projectVersion)] :: [(String, String)]
    writeScript (projectBin project </> "ghc") ["if [ \"$1\" = --info ]; then printf '%s\\n' " <> quoted (show settings) <> "; exit 0; fi", "[ \"$1\" = -ignore-dot-ghci ] || exit 1", "exec /bin/cat \"$INFECTOR_INTERFACE\""]
    let compiler = object ["id" .= compilerId, "abi-tag" .= (compilerId <> "-test"), "path" .= (projectBin project </> "ghc")]
    Lazy.writeFile (projectExpect project </> "compiler.json") (encode (object ["cabal-version" .= cabalVersion, "compiler" .= compiler]))
    traverse_ (prepareSuite project) (scenarioSuites scenario)
    writeScript (projectBin project </> "cabal") (cabalStandIn project)
    pure sessionBytes

-- | The package description with the library of @src/Layout.hs@ and a test suite of each name.
description :: [Text] -> ByteString
description names =
    encodeUtf8 . Text.unlines $
        ["cabal-version: 3.0", "name: layout", "version: 0", "library", "  exposed-modules: Layout", "  hs-source-dirs: src", "  build-depends: base", "  default-language: Haskell2010"]
            <> concat [["test-suite " <> name, "  type: exitcode-stdio-1.0", "  main-is: Main.hs", "  hs-source-dirs: test", "  build-depends: base, layout", "  default-language: Haskell2010"] | name <- names]

-- | The plan of the project: the library and each test suite of one local package, each suite with its executable.
plan :: Text -> Project -> [Text] -> ByteString
plan compilerId project names =
    Lazy.toStrict . encode $
        object
            [ "compiler-id" .= compilerId
            , "arch" .= ("aarch64" :: Text)
            , "os" .= ("osx" :: Text)
            , "install-plan" .= (unit "layout-0-inplace" "lib" Nothing : [unit ("layout-0-inplace-" <> name) ("test:" <> name) (Just (suiteExecutable project name)) | name <- names] :: [Value])
            ]
  where
    unit :: Text -> Text -> Maybe FilePath -> Value
    unit identifier component binFile =
        object $
            [ "id" .= identifier
            , "pkg-name" .= ("layout" :: Text)
            , "type" .= ("configured" :: Text)
            , "style" .= ("local" :: Text)
            , "pkg-src" .= object ["type" .= ("local" :: Text), "path" .= (projectDirectory project <> "/.")]
            , "dist-dir" .= (projectDirectory project </> "dist-infector/build/layout-0")
            , "component-name" .= component
            ]
                <> maybe [] (\path -> ["depends" .= ["layout-0-inplace" :: Text], "bin-file" .= path]) binFile

-- | Writes a suite's acts and its stand-in into the prepared tree, at the place that the plan's @bin-file@ names below the build directory.
prepareSuite :: Project -> SuiteActs -> IO ()
prepareSuite project (SuiteActs name acts) = do
    let actsFile = projectExpect project </> "acts-" <> Text.unpack name
    writeExpectation project ("acts-" <> Text.unpack name) (unlines [unwords (key : status : traced) | (key, status, traced) <- acts])
    writeScript (projectPrepared project </> "build" </> Text.unpack name </> Text.unpack name) (suiteStandIn project (spelledExecutable project name) actsFile)

{- | A suite stand-in.
It first checks that its own name is exactly the spelling that cabal started it with, the package's directory, @/./@, and the rest, and gives 119 otherwise.
It then checks the replayed environment: the added segment comes first on the search path, the removed variable is absent, and the added variable holds its value.
Its statuses are 121, 122, and 123 for those checks, and 124 for a run without a log argument.
Before it writes anything, it checks that the trace directory and the log lie inside the per-test root, without a @..@ segment.
A trace directory elsewhere gives 125, and a log elsewhere gives 126, so a defect of the core stays inside the root.
An empty per-test root in the expectations also gives 125, since the pattern of a path below it would then take any absolute path.
It appends a @start@ event to the expectations file @events@ and an @end@ event when it exits.
Both events give the value of @INFECTOR_ACTIVE@, or @baseline@, and the trace directory.
A run that a signal ends leaves no @end@ event.
It then checks by behaviour that it started with the default disposition of the broken-pipe signal, and it gives 120 otherwise.
A writer into a pipe whose reader has gone must die of the signal, status 141, instead of getting a write error.
The writer stops once its reader does, so the check can't hang, and it records the status in a file inside the per-test root.
When the expectations hold a gate for its value of @INFECTOR_ACTIVE@, or @baseline@, it waits until the test opens the gate.
When the expectations hold the pipes of a held stand-in for its value of @INFECTOR_ACTIVE@, it waits until the test releases it, as 'heldLines' says.
It then appends the value of @INFECTOR_ACTIVE@ that it got, or @baseline@, to the log that its @--log@ argument names.
Last, it traces the names of its act and ends with the act's status, or by a signal of its own.
-}
suiteStandIn :: Project -> FilePath -> FilePath -> [String]
suiteStandIn project spelled actsFile =
    [ "[ \"$0\" = " <> quoted spelled <> " ] || exit 119"
    , "e=" <> quoted (projectExpect project)
    , "first=${PATH%%:*}"
    , "PATH=/usr/bin:/bin"
    , "[ \"$first\" = \"$(cat \"$e/added-segment\")\" ] || exit 121"
    , "[ -z \"${" <> removedName <> "+set}\" ] || exit 122"
    , "[ \"${" <> addedName <> "-}\" = \"$(cat \"$e/added-value\")\" ] || exit 123"
    , "active=${INFECTOR_ACTIVE-baseline}"
    , "log="
    , "for argument in \"$@\"; do case \"$argument\" in --log=*) log=${argument#--log=} ;; esac; done"
    , "[ -n \"$log\" ] || exit 124"
    , "root=$(cat \"$e/per-test-root\")"
    , "[ -n \"$root\" ] || exit 125"
    , "case \"${INFECTOR_TRACE-}\" in *'/..'*) exit 125 ;; \"$root\"/*) ;; *) exit 125 ;; esac"
    , "case \"$log\" in *'/..'*) exit 126 ;; \"$root\"/*) ;; *) exit 126 ;; esac"
    , "[ \"$TMPDIR\" = \"$INFECTOR_TRACE.tmp\" ] && [ -d \"$TMPDIR\" ] && [ \"$HPCTIXFILE\" = \"$INFECTOR_TRACE.tix\" ] || exit 127"
    , "printf 'start %s %s\\n' \"$active\" \"$INFECTOR_TRACE\" >> \"$e/events\""
    , "trap 'printf \"end %s %s\\\\n\" \"$active\" \"$INFECTOR_TRACE\" >> \"$e/events\"' EXIT"
    , "probe=\"$root/broken-pipe-probe.$$\""
    , "( yes; echo \"$?\" > \"$probe\" ) | head -c 1 > /dev/null"
    , "[ \"$(cat \"$probe\")\" = 141 ] || exit 120"
    , "while [ -f \"$e/gate-$active\" ] && [ ! -f \"$e/open-$active\" ]; do sleep 0.1; done"
    ]
        <> heldLines "$active"
        <> [ "printf '%s\\n' \"$active\" >> \"$log\""
           , "while read -r key status names; do"
           , "  if [ \"$key\" = \"$active\" ]; then"
           , "    for name in $names; do : > \"$INFECTOR_TRACE/$name\"; done"
           , "    printf 'suite output\\n'"
           , "    printf 'suite errors\\n' 1>&2"
           , "    [ \"$status\" = kill ] && kill -KILL $$"
           , "    if [ \"$status\" = alone ]; then"
           , "      [ \"$(grep -c '^baseline$' \"$log\")\" -le 2 ] && exit 0"
           , "      if mkdir \"$e/first\"; then read -r line < \"$e/started-overlap\"; exit 1; fi"
           , "      printf 'started\\n' > \"$e/started-overlap\""
           , "      exit 0"
           , "    fi"
           , "    exit \"$status\""
           , "  fi"
           , "done < " <> quoted actsFile
           , "exit 0"
           ]

{- | The lines of a stand-in that waits while the expectations hold the pipes of "StandInPipes" for this key, a shell word.
It and two children of its own hold the liveness pipe, and only the first child reads the release pipe.
It writes the key into the start pipe and waits for the children, which end at the release.
It then closes both pipes and goes on.
When the expectations also hold the file @outlives-@ with the key, its group outlives @SIGTERM@ as 'StandInPipes.outlivingLines' says, with the marker @terminated-@ and the key.
-}
heldLines :: String -> [String]
heldLines key =
    [ "if [ -p \"$e/started-" <> key <> "\" ]; then"
    , "  [ -e \"$e/outlives-" <> key <> "\" ] && trap '' TERM"
    , "  exec 3> \"$e/alive-" <> key <> "\" 4< \"$e/release-" <> key <> "\""
    , "  read -r line <&4 | read -r line &"
    , "  [ -e \"$e/outlives-" <> key <> "\" ] && trap 'printf \"%s\\\\n\" term >> \"$e/terminated-" <> key <> "\"' TERM"
    , "  printf '%s\\n' \"" <> key <> "\" > \"$e/started-" <> key <> "\""
    , "  wait \"$!\"; while [ \"$?\" -gt 128 ]; do wait \"$!\"; done"
    , "  exec 3>&- 4<&-"
    , "fi"
    ]

{- | The cabal stand-in.
It first checks the environment that it got, with the status 201.
Second, it reads one byte of its standard input, which must be at its end: a byte gives 209, and a read that fails gives 210.
Infector's own standard input holds a line, so a cabal that inherited it fails there.
Third, it checks by behaviour that it started with the default disposition of the broken-pipe signal, as the suite stand-in does, and gives 211 otherwise.
It then checks its working directory, its arguments, and the session file, with the statuses 202 to 204.
Last, it checks the capture directory's place and emptiness, the salt, and the inherited list, with the statuses 205 to 208.
When the expectations hold the pipes of a held stand-in for the key @cabal@, it then waits until the test releases it, as 'heldLines' says.
The check of the environment leaves out the three variables of the capture and the names that the shell or the platform adds on its own.
The shell replaces a working-directory variable that names another directory, so the stand-in can't check that value and takes it from an expectation file.
It then changes the environment as cabal does and calls the wrapper for each suite in the package's directory, without the names that its own shell added.
It spells each suite's executable as the real cabal does, the package's directory, @/./@, and the rest, while the plan keeps the plain @bin-file@.
The wrapper gets that variable of infector's environment back, as cabal would pass it on.
Last, it copies the prepared tree below @--builddir@, writes its output if the scenario asks for it, and ends as the scenario says.
-}
cabalStandIn :: Project -> [String]
cabalStandIn project =
    [ "e=" <> quoted (projectExpect project)
    , "if [ \"$1\" = path ]; then"
    , "  [ \"$#\" -eq 5 ] && [ \"$2\" = --compiler-info ] && [ \"$3\" = --output-format=json ] && [ \"$4\" = \"--builddir=$(/bin/cat \"$e/root\")/dist-infector\" ] && [ \"$5\" = --project-dir=. ] || exit 203"
    , "  exec /bin/cat \"$e/compiler.json\""
    , "fi"
    , "actual=$(/usr/bin/env | /usr/bin/grep -v -e '^PWD=' -e '^SHLVL=' -e '^_=' -e '^__CF_USER_TEXT_ENCODING=' -e '^INFECTOR_CAPTURE_DIR=' -e '^INFECTOR_CAPTURE_SALT=' -e '^INFECTOR_CAPTURE_INHERITED=' | /usr/bin/sort)"
    , "[ \"$actual\" = \"$(/bin/cat \"$e/environment\")\" ] || exit 201"
    , "received_path=$PATH"
    , "PATH=/usr/bin:/bin"
    , "input=$(head -c 1) || exit 210"
    , "[ -z \"$input\" ] || exit 209"
    , "probe=\"$(dirname \"$e\")/cabal-broken-pipe-probe.$$\""
    , "( yes; echo \"$?\" > \"$probe\" ) | head -c 1 > /dev/null"
    , "[ \"$(cat \"$probe\")\" = 141 ] || exit 211"
    , "[ \"$(pwd -P)\" = \"$(cat \"$e/root\")\" ] || exit 202"
    , "if [ \"$#\" -eq 5 ] && [ \"$1\" = test ] && [ \"$2\" = all:tests ] && [ \"$3\" = --dry-run ] && [ \"$5\" = --project-dir=. ]; then"
    , "  [ \"$4\" = \"--builddir=$(cat \"$e/root\")/dist-infector\" ] || exit 203"
    , "  mkdir -p \"${4#--builddir=}/cache\" || exit 203"
    , "  cp " <> quoted (projectPrepared project </> "cache/plan.json") <> " \"${4#--builddir=}/cache/plan.json\" || exit 203"
    , "  exit 0"
    , "fi"
    , "printf '%s\\n' \"$@\" | cmp -s - \"$e/arguments\" || exit 203"
    , "builddir= session= wrapper="
    , "for argument in \"$@\"; do"
    , "  case \"$argument\" in"
    , "    --builddir=*) builddir=${argument#--builddir=} ;;"
    , "    --ghc-option=-fplugin-opt=Infector.Plugin:*) session=${argument#--ghc-option=-fplugin-opt=Infector.Plugin:} ;;"
    , "    --test-wrapper=*) wrapper=${argument#--test-wrapper=} ;;"
    , "  esac"
    , "done"
    , "cmp -s \"$session\" \"$e/session\" || exit 204"
    , "captures=$INFECTOR_CAPTURE_DIR"
    , "case \"$captures\" in \"$(cat \"$e/runs\")\"/????????????????/captures) ;; *) exit 205 ;; esac"
    , "[ -d \"$captures\" ] && [ -z \"$(ls -A \"$captures\")\" ] || exit 206"
    , "case \"$INFECTOR_CAPTURE_SALT\" in *[!0-9a-f]*) exit 207 ;; esac"
    , "[ ${#INFECTOR_CAPTURE_SALT} -eq 32 ] || exit 207"
    , "[ -n \"${INFECTOR_CAPTURE_INHERITED-}\" ] || exit 208"
    ]
        <> heldLines "cabal"
        <> [ "export " <> addedName <> "=\"$(cat \"$e/added-value\")\""
           , "suite_path=\"$(cat \"$e/added-segment\"):$received_path\""
           , "unset " <> removedName
           , "package=$(cat \"$e/root\")"
           , "without_salt="
           , "[ -f \"$e/marker\" ] && without_salt='-u INFECTOR_CAPTURE_SALT'"
           , "while read -r executable options; do"
           , "  case \"$executable\" in \"$package\"/*) spelled=\"$package/./${executable#\"$package\"/}\" ;; *) spelled=$executable ;; esac"
           , "  if [ -f \"$e/pwd\" ]; then"
           , "    (cd \"$package\" && PATH=$suite_path PWD=\"$(/bin/cat \"$e/pwd\")\" /usr/bin/env -u _ -u OLDPWD -u SHLVL $without_salt \"$wrapper\" \"$spelled\" $options)"
           , "  else"
           , "    (cd \"$package\" && PATH=$suite_path /usr/bin/env -u _ -u PWD -u OLDPWD -u SHLVL $without_salt \"$wrapper\" \"$spelled\" $options)"
           , "  fi"
           , "done < \"$e/suites\""
           , "mkdir -p \"$builddir\""
           , "cp -R \"$(dirname \"$e\")/prepared/.\" \"$builddir/\""
           , "if [ -f \"$e/noise\" ]; then"
           , "  yes cabal-output-line | head -c 1048576"
           , "  yes cabal-error-line | head -c 1048576 1>&2"
           , "fi"
           , "ending=$(cat \"$e/ending\")"
           , "[ \"$ending\" = kill ] && kill -KILL $$"
           , "exit \"$ending\""
           ]

-- | The bytes of a mebibyte of this line, repeated.
mebibyteOf :: ByteString -> ByteString
mebibyteOf line = ByteString.take 1048576 (ByteString.concat (replicate (1048576 `div` ByteString.length line + 1) line))

-- | The suite record that the report gives a suite of the project, with cabal's spelling of its executable and cabal's three changes.
suiteRecord :: Project -> Text -> IO SuiteRecord
suiteRecord project name = do
    composed <- either (assertFailure . show) pure (composition [AddedSegment (Text.pack addedSegment), InheritedValue])
    pure
        ( SuiteRecord
            (spelledExecutable project name)
            (projectDirectory project)
            ( Map.fromList
                [ (Text.pack addedName, SetTo (Text.pack addedValue))
                , (Text.pack removedName, Removed)
                , ("PATH", ComposedOf composed)
                ]
            )
        )

{- | The command line of a campaign with its report at the project's report path.
Its floor of an hour keeps the deadline of a held run out of reach, however long the test takes to release the run.
The report and the floor come last, so a case can replace both by its own reports.
-}
campaignArguments :: Project -> [String]
campaignArguments project = ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace", "--report", "json=" <> projectReport project, "--timeout-floor", "3600"]

-- | The exit status and standard error of a run, with standard error cut to its last 4000 characters, for a failure message.
describeEnd :: Run -> String
describeEnd run = "exit status: " <> show (runExitCode run) <> "\nstandard error, at most its last 4000 characters: " <> show (Text.takeEnd 4000 (decodeUtf8Lenient (runStandardError run)))

-- | Expects the run to end with this status and with nothing on standard output, which no run of infector ever writes to, and describes the run otherwise.
endsWith :: ExitCode -> Run -> Assertion
endsWith expected run = do
    unless (runExitCode run == expected) (assertFailure ("expected " <> show expected <> ", but " <> describeEnd run))
    unless (ByteString.null (runStandardOutput run)) (assertFailure ("expected nothing on standard output, but found " <> show (ByteString.length (runStandardOutput run)) <> " bytes"))

-- | Expects a completed run without output of cabal: the status and nothing on either stream.
completesWithReport :: ExitCode -> Run -> Assertion
completesWithReport expected run = do
    endsWith expected run
    assertBool (describeEnd run) ("infector: " `ByteString.isInfixOf` runStandardError run)

-- | An empty command line in a project without a workspace, with an empty @INFECTOR_CAPTURE_DIR@, which leaves infector the command-line tool.
emptyCommandLine :: FilePath -> Assertion
emptyCommandLine infector = withProject $ \project -> do
    run <- runInfector infector (projectRoot project) (projectDirectory project) [] (("INFECTOR_CAPTURE_DIR", "") : plainEnvironment project)
    endsWith (ExitFailure 64) run
    (runStandardError run, runStandardOutput run) @?= (standardErrorBytes (fst (outcomeExit (UsageFailed NoCommand))), "")
    made <- doesPathExist (projectDirectory project </> "dist-infector")
    assertBool "expected no dist-infector after a usage error" (not made)

-- | A regular file on standard input leaves the CLI and the wrapper in their usual modes.
guardArgumentsWithoutSocket :: FilePath -> Assertion
guardArgumentsWithoutSocket infector = withProject $ \project -> do
    let marker = projectDirectory project </> "unrequested"
        mark :: String
        mark = "--infector-private-command-guard"
        arguments = [mark, "group", "-", "/usr/bin/touch", marker]
        invoke = runInfector infector (projectRoot project) (projectDirectory project) arguments
    cli <- invoke (plainEnvironment project)
    endsWith (ExitFailure 64) cli
    runStandardError cli @?= standardErrorBytes (fst (outcomeExit (UsageFailed (UnknownCommand mark))))
    wrapper <- invoke (("INFECTOR_CAPTURE_DIR", projectDirectory project) : plainEnvironment project)
    endsWith (ExitFailure 5) wrapper
    runStandardError wrapper @?= "infector: capture failed: missing-salt\n"
    doesPathExist marker >>= (@?= False)

{- | An empty command line, whose usage error infector can't write, since its standard error is a pipe without a reader.
In the command-line mode, infector's exit status never depends on whether a write to its standard error works, so the run still ends with 64.
The run never reaches cabal, so nothing else writes to the broken stream.
-}
brokenStandardError :: FilePath -> Assertion
brokenStandardError infector = withProject $ \project -> do
    run <- runInfectorWithBrokenError infector (projectRoot project) (projectDirectory project) [] (plainEnvironment project)
    endsWith (ExitFailure 64) run

{- | One suite, whose baseline traces the killed and the survived mutant, and four mutants of which three are in the manifest.
The killed mutant fails with its witness, the survived one passes with its witness, and the third never reaches the suite.
The cabal stand-in writes a mebibyte to each of its output streams, and every byte arrives on infector's standard error.
-}
oneSuite :: FilePath -> Assertion
oneSuite infector = withProject $ \project -> do
    (scenario, statuses) <- standardScenario project
    run <- runScenario infector project scenario{scenarioNoise = True}
    endsWith (ExitFailure 1) run
    reportIs project ["layout-test"] statuses
    assertBool ("expected cabal's two mebibytes before the terminal report, but " <> describeEnd run) ((mebibyteOf "cabal-output-line\n" <> mebibyteOf "cabal-error-line\n") `ByteString.isPrefixOf` runStandardError run)
    runStandardOutput run @?= ""

{- | The scenario of one suite and three mutants, with the status that each gets.
The suite's baseline traces the first two, the first fails with its witness, the second passes with its witness, and the third never reaches the suite.
-}
standardScenario :: Project -> IO (Scenario, [(MutantRecord, MutantStatus, [(Text, MutantStatus)])])
standardScenario project = do
    path <- layoutPath
    mutants <- take 3 <$> fourMutants
    case mutants of
        [killed, survived, notReached] ->
            pure
                ( Scenario
                    [ SuiteActs
                        "layout-test"
                        [ ("baseline", "0", [digitsOf path killed, digitsOf path survived])
                        , (digitsOf path killed, "1", [digitsOf path killed])
                        , (digitsOf path survived, "0", [digitsOf path survived])
                        ]
                    ]
                    mutants
                    "0"
                    False
                    False
                    (plainEnvironment project)
                , [(killed, Killed, [("layout-test", Killed)]), (survived, Survived, [("layout-test", Survived)]), (notReached, NotReached, [])]
                )
        _ -> assertFailure "expected three mutants"

-- | Prepares a scenario and runs infector in the project's directory with the campaign's command line and the scenario's environment.
runScenario :: FilePath -> Project -> Scenario -> IO Run
runScenario infector project scenario = do
    _ <- prepare infector project scenario
    runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project) (scenarioEnvironment scenario)

-- | Expects the report of a completed campaign with these suites and these mutants of @src/Layout.hs@ with their statuses.
reportIs :: Project -> [Text] -> [(MutantRecord, MutantStatus, [(Text, MutantStatus)])] -> Assertion
reportIs = reportWith Nothing

{- | Expects the report of a campaign whose baselines passed, with these suites and these mutants of @src/Layout.hs@ with their statuses.
The report records the given status of a campaign that ended early, or else the status that the mutants derive.
-}
reportWith :: Maybe ExitStatus -> Project -> [Text] -> [(MutantRecord, MutantStatus, [(Text, MutantStatus)])] -> Assertion
reportWith ended project names statuses = do
    path <- layoutPath
    records <- traverse (\name -> (,) ("layout:test:" <> name) <$> suiteRecord project name) names
    report <- expectedBytes (projectReport project)
    let runs = Map.fromList [(mutantRecordId path mutant, Map.fromList [("layout:test:" <> name, verdict) | (name, verdict) <- suites]) | (mutant, _, suites) <- statuses]
    report @?= encodeReportWithSources (Map.mapMaybe sourceText (Map.singleton path layoutSource)) ended Map.empty runs (Report (Map.fromList records) (Map.singleton path [ReportedMutant mutant status | (mutant, status, _) <- statuses]))

-- | The standard error of a run that ends with this campaign failure.
failureBytes :: CampaignFailure -> ByteString
failureBytes failure = standardErrorBytes (fst (outcomeExit (CampaignStopped failure)))

-- | The lines of a suite's log of @INFECTOR_ACTIVE@.
logOf :: Project -> Text -> IO [String]
logOf project name = lines . Text.unpack . decodeUtf8Lenient <$> expectedBytes (projectLogs project </> Text.unpack name <> ".log")

-- | The entries of the runs directory in ascending order, where a missing runs directory fails the case as an assertion.
runsEntries :: Project -> IO [FilePath]
runsEntries project = try (listDirectory (projectDirectory project </> "dist-infector/infector/runs")) >>= either (\(_ :: IOException) -> assertFailure "expected a runs directory below dist-infector") (pure . sort)

{- | Two suites in the order of their ids: @layout-doctests@ and then @layout-test@, with four mutants.
The killed mutant fails in the first suite, so the second never gets it.
The survived mutant is outside the first suite's reach, so the first never gets it.
The first suite witnesses the not-activated mutant and passes, and the second passes without a witness.
The fourth mutant never reaches a suite.
-}
twoSuites :: FilePath -> Assertion
twoSuites infector = withProject $ \project -> do
    path <- layoutPath
    mutants <- fourMutants
    case mutants of
        [killed, survived, notReached, notActivated] -> do
            let digits = digitsOf path
                doctests = SuiteActs "layout-doctests" [("baseline", "0", [digits killed, digits notActivated]), (digits killed, "1", [digits killed]), (digits notActivated, "0", [digits notActivated])]
                layoutTest = SuiteActs "layout-test" [("baseline", "0", [digits killed, digits survived, digits notActivated]), (digits killed, "1", [digits killed]), (digits survived, "0", [digits survived]), (digits notActivated, "0", [])]
            run <- runScenario infector project (Scenario [doctests, layoutTest] mutants "0" False False (plainEnvironment project))
            completesWithReport (ExitFailure 1) run
            reportIs project ["layout-doctests", "layout-test"] [(killed, Killed, [("layout-doctests", Killed)]), (survived, Survived, [("layout-test", Survived)]), (notReached, NotReached, []), (notActivated, NotActivated, [("layout-doctests", Survived), ("layout-test", NotActivated)])]
            logs <- traverse (logOf project) ["layout-doctests", "layout-test"]
            logs @?= [replicate 2 "baseline" <> sort [digits killed, digits notActivated], replicate 2 "baseline" <> sort [digits survived, digits notActivated]]
            runStandardOutput run @?= ""
        _ -> assertFailure "expected four mutants"

{- | Markers on three channels of the environment, none of which may leave the parent.
They're the value of a variable that cabal leaves alone, a segment of the search path that cabal prepends to, and the value of the variable that cabal removes.
No marker appears in the name or the bytes of any file below @dist-infector@, in the report, or on either stream.
The positive control: the run has its statuses, and the same search finds the value that cabal added, also in the files below @dist-infector@.
A search that saw no file would thus fail the case.
-}
noLeak :: FilePath -> Assertion
noLeak infector = withProject $ \project -> do
    let segment = projectRoot project </> "contract-leak-beta"
        environment = [("PATH", projectBin project <> ":" <> segment), ("HOME", "/work/home"), ("API_TOKEN", "contract-leak-alpha"), (removedName, "contract-leak-gamma")]
    createDirectoryIfMissing True segment
    (scenario, statuses) <- standardScenario project
    run <- runScenario infector project scenario{scenarioEnvironment = environment}
    completesWithReport (ExitFailure 1) run
    reportIs project ["layout-test"] statuses
    files <- filesBelow (projectDirectory project </> "dist-infector")
    regular <- filterM (\file -> (&&) <$> doesFileExist file <*> (not <$> pathIsSymbolicLink file)) files
    contents <- traverse expectedBytes regular
    report <- expectedBytes (projectReport project)
    let channels = map (encodeUtf8 . Text.pack) files <> contents <> [report, runStandardOutput run, runStandardError run]
        found value = [() | channel <- channels, encodeUtf8 (Text.pack value) `ByteString.isInfixOf` channel]
    [marker | marker <- ["contract-leak-alpha", "contract-leak-beta", "contract-leak-gamma"], not (null (found marker))] @?= []
    assertBool "expected the search to find the value that cabal added" (not (null (found addedValue)))
    assertBool "expected the files below dist-infector to hold the value that cabal added" (any (encodeUtf8 (Text.pack addedValue) `ByteString.isInfixOf`) contents)

-- | The paths of every entry below a directory at any depth, without following a symbolic link.
filesBelow :: FilePath -> IO [FilePath]
filesBelow directory = do
    names <- listDirectory directory
    concat
        <$> traverse
            ( \name -> do
                let path = directory </> name
                link <- pathIsSymbolicLink path
                isDirectory <- doesDirectoryExist path
                if link then pure [path] else if isDirectory then (path :) <$> filesBelow path else pure [path]
            )
            names

-- | The standard scenario with the cabal stand-in ending this way, which ends infector with this status and this failure alone on standard error.
cabalEnds :: FilePath -> String -> ExitCode -> CampaignFailure -> Assertion
cabalEnds infector ending status failure = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    run <- runScenario infector project scenario{scenarioCabalEnding = ending}
    endsWith status run
    (runStandardError run, runStandardOutput run) @?= (failureBytes failure, "")

-- | The wrapper gets no salt, so it leaves a failure marker and its own line on standard error, and the cabal stand-in still exits with 0.
failureMarker :: FilePath -> Assertion
failureMarker infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    run <- runScenario infector project scenario{scenarioMarker = True}
    endsWith (ExitFailure 5) run
    (runStandardError run, runStandardOutput run) @?= ("infector: capture failed: missing-salt\n" <> failureBytes (CaptureFailed ["missing-salt"]), "")

-- | The search path holds one empty directory of the per-test root, so the run reaches no cabal on any machine.
cabalMissing :: FilePath -> Assertion
cabalMissing infector = withProject $ \project -> do
    let empty = projectRoot project </> "empty"
    createDirectoryIfMissing True empty
    (scenario, _) <- standardScenario project
    run <- runScenario infector project scenario{scenarioEnvironment = [("PATH", empty), ("HOME", "/work/home")]}
    endsWith (ExitFailure 5) run
    (runStandardError run, runStandardOutput run) @?= (failureBytes CabalDidNotStart, "")

{- | The standard scenario with a project file and a relative report destination whose directory doesn't exist.
The run ends with the destination's fixed line before it makes the workspace, so it starts no cabal and provisions no plugin.
The project file asks for cabal's dry run, whose stand-in would make the workspace, so the missing workspace shows that no dry run started.
-}
missingReportDirectory :: FilePath -> Assertion
missingReportDirectory infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    ByteString.writeFile (projectDirectory project </> "cabal.project") "packages: .\n"
    let arguments = take 5 (campaignArguments project) <> ["--report", "json=missing/report.json"]
        line = abortLine (ResolveReportDestination (projectDirectory project </> "missing/report.json") id)
    run <- runInfector infector (projectRoot project) (projectDirectory project) arguments (scenarioEnvironment scenario)
    workspace <- doesPathExist (projectDirectory project </> "dist-infector")
    (runExitCode run, runStandardError run, runStandardOutput run, workspace) @?= (ExitFailure 5, standardErrorBytes [line], "", False)

{- | The standard scenario with these report destinations, of which the run refuses the one at this path below the project.
Another destination lies directly in the build directory of a project that holds no workspace yet.
The run asks for each destination outside the build directory before it makes that directory.
It thus ends with the refused destination's fixed line and makes nothing.
-}
nothingMadeAfterRefusal :: [String] -> FilePath -> FilePath -> Assertion
nothingMadeAfterRefusal reports refused infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    let arguments = take 5 (campaignArguments project) <> concatMap (\report -> ["--report", report]) reports
        line = abortLine (ResolveReportDestination (projectDirectory project </> refused) id)
    run <- runInfector infector (projectRoot project) (projectDirectory project) arguments (scenarioEnvironment scenario)
    workspace <- doesPathExist (projectDirectory project </> "dist-infector")
    (runExitCode run, runStandardError run, runStandardOutput run, workspace) @?= (ExitFailure 5, standardErrorBytes [line], "", False)

{- | The standard scenario with both formats at @dist-infector/report.json@, in a project that holds no workspace yet.
The run makes the build directory for those destinations and then ends with the usage error, before the campaign writes the ignore file.
The build directory thus stays empty, and git lists no empty directory.
A run that made no build directory gives no listing, which the comparison shows beside the run's status and standard error.
-}
emptyWorkspaceAfterConflict :: FilePath -> Assertion
emptyWorkspaceAfterConflict infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    let arguments = take 5 (campaignArguments project) <> ["--report", "json=dist-infector/report.json", "--report", "stryker=dist-infector/report.json"]
        usage = fst (outcomeExit (UsageFailed (ConflictingReportDestination (projectDirectory project </> "dist-infector" </> "report.json"))))
    run <- runInfector infector (projectRoot project) (projectDirectory project) arguments (scenarioEnvironment scenario)
    left <- either (\(_ :: IOException) -> Nothing) Just <$> try (listDirectory (projectDirectory project </> "dist-infector"))
    (runExitCode run, runStandardError run, runStandardOutput run, left) @?= (ExitFailure 64, standardErrorBytes usage, "", Just [])

{- | The standard scenario with the relative report destination @dist-infector/report.json@ in a project that holds no workspace yet.
The run makes the build directory before it checks the destination, so the campaign completes and the workspace holds the report.
-}
reportInWorkspace :: FilePath -> Assertion
reportInWorkspace infector = withProject $ \project -> do
    (scenario, statuses) <- standardScenario project
    run <- runScenario infector project{projectReport = "dist-infector" </> "report.json"} scenario
    endsWith (ExitFailure 1) run
    reportIs project{projectReport = projectDirectory project </> "dist-infector" </> "report.json"} ["layout-test"] statuses

{- | The standard scenario with the Stryker destination @dist-infector/stryker.json@ alone, in a project that holds no workspace yet.
The run makes the build directory for a Stryker destination as it does for a native one, so the campaign completes and the workspace holds the report.
-}
strykerReportInWorkspace :: FilePath -> Assertion
strykerReportInWorkspace infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    let arguments = take 5 (campaignArguments project) <> ["--report", "stryker=dist-infector/stryker.json"]
    run <- runInfector infector (projectRoot project) (projectDirectory project) arguments (scenarioEnvironment scenario)
    written <- doesFileExist (projectDirectory project </> "dist-infector" </> "stryker.json")
    (runExitCode run, runStandardOutput run, written) @?= (ExitFailure 1, "", True)

{- | The standard scenario with a standard error that no line can reach, since it's a pipe without a reader.
Every line of infector fails to arrive, and the campaign still ends with its report and its status.
The cabal stand-in of the scenario writes nothing, so the broken stream never ends it.
-}
closedStandardError :: FilePath -> Assertion
closedStandardError infector = withProject $ \project -> do
    (scenario, statuses) <- standardScenario project
    _ <- prepare infector project scenario
    run <- runInfectorWithBrokenError infector (projectRoot project) (projectDirectory project) (campaignArguments project) (scenarioEnvironment scenario)
    endsWith (ExitFailure 1) run
    reportIs project ["layout-test"] statuses

{- | The standard scenario, whose suite waits in each run for the test to read the line that infector wrote before the run.
The baselines wait for the line before them, the first mutant's run for the count, and the second mutant's run for the first mutant's line.
A line that sat in a buffer until infector ended would keep its gate shut, so the wait of 'openingGates' would pass its bound.
-}
streamedProgress :: FilePath -> Assertion
streamedProgress infector = withProject $ \project -> do
    path <- layoutPath
    (scenario, statuses) <- standardScenario project
    measured <- case sortOn (mutantRecordId path) [mutant | (mutant, status, _) <- statuses, status /= NotReached] of
        [first, second] -> pure [digitsOf path first, digitsOf path second]
        _ -> assertFailure "expected two measured mutants"
    let gates :: [(ByteString, String)]
        gates = zip ["infector: running 1 suite twice without a mutation", "infector: 3 mutants selected: 2 to measure, 1 not-reached", "infector: [1/2] "] ("baseline" : measured)
    _ <- prepare infector project scenario
    traverse_ (\(_, key) -> writeExpectation project ("gate-" <> key) "") gates
    run <- runInfectorReadingError (openingGates project gates) infector (projectRoot project) (projectDirectory project) (campaignArguments project) (scenarioEnvironment scenario)
    completesWithReport (ExitFailure 1) run
    reportIs project ["layout-test"] statuses
    opened <- traverse (\(_, key) -> doesFileExist (projectExpect project </> "open-" <> key)) gates
    opened @?= map (const True) gates

{- | Reads standard error line by line, opens each gate once a line starts with the gate's text, and gives every line that it read.
A gate opens as a file of the expectations, which a stand-in waits for without a limit of its own.
The wait for each line has the bound of 'awaited' instead, and its failure names the gates that are still shut.
-}
openingGates :: Project -> [(ByteString, String)] -> Handle -> IO ByteString
openingGates project = go []
  where
    go :: [ByteString] -> [(ByteString, String)] -> Handle -> IO ByteString
    go seen gates handle = awaited ("the next line of standard error while the gates " <> show (map snd gates) <> " are shut") (nextLine handle) >>= maybe (pure (ByteString.concat (reverse seen))) (opening seen gates handle)

    opening :: [ByteString] -> [(ByteString, String)] -> Handle -> ByteString -> IO ByteString
    opening seen gates handle line = do
        let (opened, shut) = partition ((`ByteString.isPrefixOf` line) . fst) gates
        traverse_ (\(_, key) -> writeExpectation project ("open-" <> key) "") opened
        go ((line <> "\n") : seen) shut handle

    nextLine :: Handle -> IO (Maybe ByteString)
    nextLine handle = hIsEOF handle >>= \atEnd -> if atEnd then pure Nothing else Just <$> Char8.hGetLine handle

{- | A campaign without an explicit plugin and with an empty cache, whose stand-in for the plugin's build waits until the test has read the line that names the build.
A line that came after the build would keep the gate shut, so the wait of 'openingGates' would pass its bound.
The build fails after the gate, so the run ends with the line of the plugin's provision.
-}
pluginBuildLine :: FilePath -> Assertion
pluginBuildLine infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    let noted = projectExpect project </> "built-after-line"
        gate = projectExpect project </> "open-plugin"
    bundledPluginCabal project ["until [ -f " <> quoted gate <> " ]; do sleep 0.1; done", ": > " <> quoted noted, "exit 1"]
    run <- runInfectorReadingError (openingGates project [("infector: building the bundled plugin", "plugin")]) infector (projectRoot project) (projectDirectory project) (bundledArguments project) (bundledEnvironment project scenario)
    passed <- doesFileExist noted
    (runStandardError run, passed, runExitCode run) @?= ("infector: building the bundled plugin, or reusing its cached build\n" <> failureBytes (PluginProvisionFailed "the offline build of lib:infector-plugin failed"), True, ExitFailure 4)

{- | The standard scenario with @--since@ under @LANG=C@, whose Git stand-in writes a changed line with bytes beyond ASCII.
The line holds a character in UTF-8 and a byte that isn't UTF-8, so neither an ASCII decoder nor a strict UTF-8 decoder takes it.
The diff covers every line of the file, so the campaign selects every mutant and ends with the standard scenario's counts.
-}
nonAsciiDiff :: FilePath -> Assertion
nonAsciiDiff infector = withProject $ \project -> do
    (plain, statuses) <- standardScenario project
    let scenario = plain{scenarioEnvironment = ("LANG", "C") : scenarioEnvironment plain}
    _ <- prepare infector project scenario
    gitStandIn project "printf '@@ -1,0 +1,100 @@\\n+title = \"\\303\\211lan \\351\"\\n'"
    run <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project <> ["--since", "HEAD"]) (scenarioEnvironment scenario)
    (runExitCode run, take 1 (reverse (Char8.lines (runStandardError run)))) @?= (ExitFailure 1, [encodeUtf8 (summaryLine (summarize [status | (_, status, _) <- statuses]))])

{- | The standard scenario with @--since@, where each helper notes its start, writes a line on standard error, and then ends with 0 as its stand-in does.
Cabal does so for its @path@ command alone, since the user gets the standard error of cabal's test command.
Git writes 2000 lines of 64 bytes instead, more than a pipe holds, so it ends only because infector reads them while it runs.
None of those lines reaches the user, and the campaign ends with the standard scenario's counts.
-}
quietHelpers :: FilePath -> Assertion
quietHelpers infector = withProject $ \project -> do
    (scenario, statuses) <- standardScenario project
    _ <- prepare infector project scenario
    gitStandIn project "printf '@@ -1,0 +1,100 @@\\n'"
    let started = projectExpect project </> "helpers-started"
        oneLine, beyondPipe :: String
        oneLine = "printf 'noise of a helper that ends with 0\\n' >&2"
        beyondPipe = "i=0; while [ \"$i\" -lt 2000 ]; do i=$((i + 1)); printf 'noise of a helper that ends with 0, line %022d\\n' \"$i\" >&2; done"
        withNoise :: (String, String, String) -> IO ()
        withNoise (tool, condition, noise) = do
            let quiet = projectBin project </> "quiet-" <> tool
            renameFile (projectBin project </> tool) quiet
            writeScript (projectBin project </> tool) ["if " <> condition <> "; then", "  printf '%s\\n' " <> quoted tool <> " >> " <> quoted started, "  " <> noise, "fi", "exec " <> quoted quiet <> " \"$@\""]
    traverse_ withNoise [("cabal", "[ \"$1\" = path ]", oneLine), ("git", "true", beyondPipe), ("ghc", "[ \"$1\" = --info ]", oneLine), ("ghc-pkg", "true", oneLine)]
    run <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project <> ["--since", "HEAD"]) (scenarioEnvironment scenario)
    helpers <- Set.fromList . lines <$> readFile started
    let written = Char8.lines (runStandardError run)
    (runExitCode run, helpers, filter ("noise" `ByteString.isInfixOf`) written, take 1 (reverse written))
        @?= (ExitFailure 1, Set.fromList ["cabal", "git", "ghc", "ghc-pkg"], [], [encodeUtf8 (summaryLine (summarize [status | (_, status, _) <- statuses]))])

{- | The standard scenario with @--since@, whose Git stand-in fails its @diff@ command after a line on standard error.
That line reaches the user just before the fixed line of the request for the changes.
-}
failedGitDiff :: FilePath -> Assertion
failedGitDiff infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    gitStandIn project "printf 'fatal: the diff stand-in read no object\\n' >&2; exit 128"
    run <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project <> ["--since", "HEAD"]) (scenarioEnvironment scenario)
    (runStandardError run, runExitCode run)
        @?= ("infector: checking the build's mutants\nfatal: the diff stand-in read no object\n" <> standardErrorBytes [abortLine (ReadChangedLines (projectDirectory project) (GitCommit standInCommit) [] id)], ExitFailure 5)

{- | The standard scenario with @--since@, whose Git stand-in ends its @diff@ command with 0 after a hunk header with a negative count.
No patch holds such a count, so the run ends with the fixed line of the request for the changes instead of a selection.
-}
negativeHunkCount :: FilePath -> Assertion
negativeHunkCount infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    gitStandIn project "printf '@@ -1 +1,-2 @@\\n'"
    run <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project <> ["--since", "HEAD"]) (scenarioEnvironment scenario)
    (runStandardError run, runExitCode run)
        @?= ("infector: checking the build's mutants\n" <> standardErrorBytes [abortLine (ReadChangedLines (projectDirectory project) (GitCommit standInCommit) [] id)], ExitFailure 5)

{- | The standard scenario with a compiler that fails, and then with a @ghc-pkg@ that fails, each after a line on standard error.
Each line reaches the user before the line of the plugin's registration that the failure leads to.
-}
failedRegistrationHelpers :: FilePath -> Assertion
failedRegistrationHelpers infector = do
    let failures :: [(FilePath, String, Text)]
        failures = [("ghc", "ghc: the info stand-in failed", "the selected GHC did not report its library directory and version"), ("ghc-pkg", "ghc-pkg: the describe stand-in failed", "cannot read the registration for unit infector-plugin-0-inplace")]
    ends <- traverse (\(tool, line, _) -> withProject (endWithFailing tool line)) failures
    ends @?= [(Char8.pack line <> "\n" <> failureBytes (PluginProvisionFailed reason), ExitFailure 4) | (_, line, reason) <- failures]
  where
    endWithFailing :: FilePath -> String -> Project -> IO (ByteString, ExitCode)
    endWithFailing tool line project = do
        (scenario, _) <- standardScenario project
        _ <- prepare infector project scenario
        writeScript (projectBin project </> tool) ["printf '%s\\n' " <> quoted line <> " >&2", "exit 1"]
        run <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project) (scenarioEnvironment scenario)
        pure (runStandardError run, runExitCode run)

{- | Puts a Git stand-in on the search path, which names one commit for any revision and no untracked file.
This shell command answers its @diff@ command.
-}
gitStandIn :: Project -> String -> IO ()
gitStandIn project diff = writeScript (projectBin project </> "git") ["[ \"$1\" = --literal-pathspecs ] || exit 1", "case \"$2\" in", "  rev-parse) printf '%s\\n' " <> standInCommit <> " ;;", "  ls-files) ;;", "  diff) " <> diff <> " ;;", "  *) exit 1 ;;", "esac"]

-- | The commit that the Git stand-in names.
standInCommit :: String
standInCommit = "0123456789abcdef0123456789abcdef01234567"

{- | A campaign without an explicit plugin, whose stand-in for the plugin's build fails after 2000 lines of 64 bytes on standard error and a line on standard output.
Those 128000 bytes are more than a pipe holds, so the build ends only because infector reads them while the build runs.
The last 4096 bytes of that standard error reach the user, the last 64 lines, between the line that names the build and the provision's line.
Nothing of the build's standard output does.
-}
failedPluginBuild :: FilePath -> Assertion
failedPluginBuild infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    bundledPluginCabal project ["i=0", "while [ \"$i\" -lt 2000 ]; do i=$((i + 1)); printf 'build error %051d\\n' \"$i\" >&2; done", "printf 'build output\\n'", "exit 1"]
    run <- runInfector infector (projectRoot project) (projectDirectory project) (bundledArguments project) (bundledEnvironment project scenario)
    let relayed = Char8.unlines [Char8.pack ("build error " <> replicate (51 - length (show number)) '0' <> show number) | number <- [1937 .. 2000 :: Int]]
    (runStandardError run, runStandardOutput run, runExitCode run)
        @?= ("infector: building the bundled plugin, or reusing its cached build\n" <> relayed <> failureBytes (PluginProvisionFailed "the offline build of lib:infector-plugin failed"), "", ExitFailure 4)

{- | The standard scenario with a cabal whose @path@ command fails after a line on standard error.
That line reaches the user before the fixed line of the request for the compiler.
-}
failedCabalPath :: FilePath -> Assertion
failedCabalPath infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    _ <- prepare infector project scenario
    writeScript (projectBin project </> "cabal") ["[ \"$1\" = path ] || exit 213", "printf 'cabal: the path stand-in found no project\\n' >&2", "exit 1"]
    run <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project) (scenarioEnvironment scenario)
    (runStandardError run, runStandardOutput run, runExitCode run)
        @?= ("cabal: the path stand-in found no project\n" <> standardErrorBytes [abortLine (ReadProjectCompiler (projectDirectory project) id)], "", ExitFailure 5)

{- | Puts a cabal stand-in for the provision of the bundled plugin before the scenario's stand-in, which gets every other command without @XDG_CACHE_HOME@.
It names GHC 9.14.2 with cabal 3.18.2.0 and a tag of the binary interface, so infector provisions the bundled plugin.
These lines stand in for the plugin's build.
-}
bundledPluginCabal :: Project -> [String] -> IO ()
bundledPluginCabal project build = do
    let campaignCabal = projectBin project </> "campaign-cabal"
    renameFile (projectBin project </> "cabal") campaignCabal
    writeScript (projectBin project </> "cabal") $
        [ "PATH=/usr/bin:/bin"
        , "if [ \"$1\" = path ]; then"
        , "  printf '%s\\n' " <> quoted "{\"cabal-version\":\"3.18.2.0\",\"compiler\":{\"id\":\"ghc-9.14.2\",\"path\":\"/nonexistent/ghc\",\"abi-tag\":\"stand-in\"}}"
        , "  exit 0"
        , "fi"
        , "case \"$1\" in --config-file=*) ;; *) exec /usr/bin/env -u XDG_CACHE_HOME " <> quoted campaignCabal <> " \"$@\" ;; esac"
        ]
            <> build

-- | The command line of a campaign that provisions the bundled plugin, since it names no plugin registration.
bundledArguments :: Project -> [String]
bundledArguments project = ["run", "--report", "json=" <> projectReport project]

-- | The scenario's environment with a cache of the per-test root, which holds no build of the plugin before the run.
bundledEnvironment :: Project -> Scenario -> [(String, String)]
bundledEnvironment project scenario = ("XDG_CACHE_HOME", projectRoot project </> "cache") : scenarioEnvironment scenario

-- | The suite's baseline fails, and the failure names the baseline's two output files, which hold what the suite wrote.
failedBaseline :: FilePath -> Assertion
failedBaseline infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    run <- runScenario infector project scenario{scenarioSuites = [SuiteActs "layout-test" [("baseline", "1", [])]]}
    entries <- runsEntries project
    runId <- case entries of
        [one] -> pure one
        _ -> assertFailure ("expected one run, but found " <> show (length entries) <> " entries")
    let baseline = projectDirectory project </> "dist-infector/infector/runs" </> runId </> "baseline"
    endsWith (ExitFailure 3) run
    (runStandardError run, runStandardOutput run)
        @?= ("infector: checking the build's mutants\ninfector: running 1 suite twice without a mutation\n" <> failureBytes (BaselineFailedIn "layout:test:layout-test" (ExitedWith 1) (baseline </> "1.stdout") (baseline </> "1.stderr")), "")
    outputs <- traverse expectedBytes [baseline </> "1.stdout", baseline </> "1.stderr"]
    outputs @?= ["suite output\n", "suite errors\n"]

-- | The suite's baseline witnesses the one mutant, and the mutant's run traces it and dies of a signal, which kills the mutant.
killedBySignal :: FilePath -> Assertion
killedBySignal infector = withProject $ \project -> do
    path <- layoutPath
    mutants <- take 1 <$> fourMutants
    let traced = map (digitsOf path) mutants
        acts :: [(String, String, [String])]
        acts = ("baseline", "0", traced) : [(name, "kill", [name]) | name <- traced]
    run <- runScenario infector project (Scenario [SuiteActs "layout-test" acts] mutants "0" False False (plainEnvironment project))
    completesWithReport ExitSuccess run
    reportIs project ["layout-test"] [(mutant, Killed, [("layout-test", Killed)]) | mutant <- mutants]

-- | A regular file at @dist-infector@, which the workspace's directories can't go below.
workspaceOnFile :: FilePath -> Assertion
workspaceOnFile infector = withProject $ \project -> do
    let directory = projectDirectory project
    ByteString.writeFile (directory </> "dist-infector") "file\n"
    (scenario, _) <- standardScenario project
    run <- runScenario infector project scenario
    endsWith (ExitFailure 5) run
    (runStandardError run, runStandardOutput run) @?= (standardErrorBytes [abortLine (MakeDirectories [directory </> "dist-infector/infector/sessions", directory </> "dist-infector/infector/runs"] ())], "")
    bytes <- expectedBytes (directory </> "dist-infector")
    bytes @?= "file\n"

{- | A start through a symbolic link to the project's directory and through one to the executable, with a name that the environment repeats.
The environment's working-directory variable names another directory of the per-test root, so a working directory taken from that variable fails the run.
Cabal gets the canonical root as its working directory and in @--builddir@, the canonical executable in @--test-wrapper@, and the first entry of the repeated name.
The compiler gets infector's own value of the variable that names an interface, whatever value the environment holds.

A known limit of this platform: the system calls for the working directory and the executable's path already give physical paths here.
An interpreter that skips the canonicalization of either thus passes the two link cases on macOS, and no test here can fail it.
-}
processState :: FilePath -> Assertion
processState infector = withProject $ \project -> do
    let linkedDirectory = projectRoot project </> "work" </> "linked"
        linkedExecutable = projectRoot project </> "tools" </> "infector"
        elsewhere = projectRoot project </> "work" </> "elsewhere"
    real <- canonicalizePath infector
    createDirectoryLink (projectDirectory project) linkedDirectory
    createDirectoryIfMissing True (takeDirectory linkedExecutable)
    createDirectoryIfMissing True elsewhere
    createFileLink real linkedExecutable
    (scenario, statuses) <- standardScenario project
    let environment = ("REPEATED", "first") : ("INFECTOR_INTERFACE", "/work/inherited.hi") : ("PWD", elsewhere) : plainEnvironment project <> [("REPEATED", "second")]
    _ <- prepare infector project scenario{scenarioEnvironment = environment}
    run <- runInfector linkedExecutable (projectRoot project) linkedDirectory (campaignArguments project) environment
    completesWithReport (ExitFailure 1) run
    reportIs project ["layout-test"] statuses

-- | Two runs in one project, the second with @--fresh@, with an entry that's no run beside the first run's directory before the second run.
secondRun :: FilePath -> Assertion
secondRun infector = withProject $ \project -> do
    (scenario, _) <- standardScenario project
    first <- runScenario infector project scenario
    completesWithReport (ExitFailure 1) first
    afterFirst <- runsEntries project
    ByteString.writeFile (projectDirectory project </> "dist-infector/infector/runs/notes") "notes\n"
    second <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project <> ["--fresh"]) (scenarioEnvironment scenario)
    completesWithReport (ExitFailure 1) second
    afterSecond <- runsEntries project
    let runsAfterSecond = filter (/= "notes") afterSecond
    (length afterFirst, length runsAfterSecond, "notes" `elem` afterSecond, any (`elem` afterFirst) runsAfterSecond) @?= (1, 1, True, False)

{- | Sends @SIGKILL@ only to infector once the stand-in starts.
The stand-in and its children must close the liveness pipe without a release from the test.
A child can hold standard error open, so the test waits for the group to end before it reads the stream.
-}
stopCampaignAt :: FilePath -> Project -> Scenario -> [String] -> String -> StandInPipes -> Assertion
stopCampaignAt infector project scenario arguments key pipes = do
    run <-
        runInfectorInterruptible
            DefaultSignals
            ( \started -> do
                startedWithin pipes >>= (@?= Just key)
                signalProcess sigKILL (interruptibleProcess started)
                endedWithin pipes >>= assertBool "expected the held group to end after infector alone got SIGKILL"
                awaited "infector's standard error to end" (interruptibleDrain started)
            )
            infector
            (projectRoot project)
            (projectDirectory project)
            arguments
            (scenarioEnvironment scenario)
    endsWith (ExitFailure (negate (fromIntegral sigKILL))) run
    doesPathExist (projectReport project) >>= (@?= False)

{- | The first campaign stops during the second measured mutant's run.
The second campaign measures only that mutant, and the third measures none.
Both write the same report as a campaign that measured both mutants.
-}
killedCampaign :: FilePath -> Assertion
killedCampaign infector = withProject $ \project -> do
    path <- layoutPath
    (scenario, statuses) <- standardScenario project
    (first, second) <- case sortOn (mutantRecordId path) [mutant | (mutant, status, _) <- statuses, status /= NotReached] of
        [one, other] -> pure (digitsOf path one, digitsOf path other)
        _ -> assertFailure "expected two measured mutants"
    _ <- prepare infector project scenario
    let again = runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project) (scenarioEnvironment scenario)
    withStandInPipes (projectExpect project) second (stopCampaignAt infector project scenario (campaignArguments project) second)
    journaled <- journalMutants project
    journaled @?= [first]
    resumed <- again
    completesWithReport (ExitFailure 1) resumed
    reportIs project ["layout-test"] statuses
    journalLines resumed @?= ["infector: the journal decides 1 of the 2 mutants to measure", "infector: [2/2]"]
    logOf project "layout-test" >>= (@?= ["baseline", "baseline", first, "baseline", "baseline", second])
    third <- again
    completesWithReport (ExitFailure 1) third
    reportIs project ["layout-test"] statuses
    journalLines third @?= ["infector: the journal decides 2 of the 2 mutants to measure"]
    logOf project "layout-test" >>= (@?= ["baseline", "baseline", first, "baseline", "baseline", second, "baseline", "baseline"])
    journalMutants project >>= (@?= [first, second])
  where
    -- The journal's line on standard error, and the position of each mutant's line, whose time varies.
    journalLines :: Run -> [ByteString]
    journalLines run =
        [ if "infector: [" `ByteString.isPrefixOf` line then ByteString.take 15 line else line
        | line <- Char8.lines (runStandardError run)
        , any (`ByteString.isPrefixOf` line) ["infector: the journal", "infector: ["]
        ]

-- | The mutants of the journal's lines in their order, by their digits, where a line without a record fails the case.
journalMutants :: Project -> IO [String]
journalMutants project = do
    bytes <- expectedBytes (projectDirectory project </> "dist-infector/infector/journal.jsonl")
    traverse mutantOf (decodeJournal bytes)
  where
    mutantOf :: JournalLine -> IO String
    mutantOf line = case line of
        JournalEntry record -> pure (Text.unpack (renderMutantId (recordMutant record)))
        _ -> assertFailure ("expected only records in the journal, but found " <> show line)

{- | One suite whose baseline acts with this status and traces four mutants, with the status that each gets, and the mutants' digits in ascending order of their IDs.
A serial campaign runs the mutants in that order.
The first and the third of that order fail with their witness, and the others pass with theirs.
-}
parallelScenario :: Project -> String -> IO (Scenario, [(MutantRecord, MutantStatus, [(Text, MutantStatus)])], (String, String, String, String))
parallelScenario project baseline = do
    path <- layoutPath
    mutants <- fourMutants
    let verdicts :: [(String, (String, MutantStatus))]
        verdicts = zip (map (digitsOf path) (sortOn (mutantRecordId path) mutants)) (cycle [("1", Killed), ("0", Survived)])
        acts :: [(String, String, [String])]
        acts = ("baseline", baseline, map fst verdicts) : [(digits, code, [digits]) | (digits, (code, _)) <- verdicts]
        statusOf mutant = maybe Survived snd (lookup (digitsOf path mutant) verdicts)
    case map fst verdicts of
        [first, second, third, fourth] ->
            pure
                ( Scenario [SuiteActs "layout-test" acts] mutants "0" False False (plainEnvironment project)
                , [(mutant, statusOf mutant, [("layout-test", statusOf mutant)]) | mutant <- mutants]
                , (first, second, third, fourth)
                )
        _ -> assertFailure "expected four mutants"

-- | The waiting runs by key and the lines read from standard error in reverse order.
type Held :: Type
data Held = Held
    { heldStarted :: Interruptible
    , heldPipes :: Map.Map String StandInPipes
    , heldSeen :: IORef [ByteString]
    }

{- | Runs infector with these arguments while the run of each key waits for the test through pipes of its own, as 'heldLines' says.
Each key names one run, so no two stand-ins open the same pipes.
The run's standard error holds the lines that the action read and the rest.
A failure of the action sends @SIGKILL@ to infector alone and waits for the held groups to end, so no stand-in outlives the case.
-}
heldCampaign :: FilePath -> Project -> Scenario -> [String] -> [String] -> (Held -> Assertion) -> IO Run
heldCampaign infector project scenario arguments keys action = holding keys Map.empty
  where
    holding :: [String] -> Map.Map String StandInPipes -> IO Run
    holding remaining pipes = case remaining of
        key : rest -> withStandInPipes (projectExpect project) key (\held -> holding rest (Map.insert key held pipes))
        [] -> do
            seen <- newIORef []
            runInfectorInterruptible DefaultSignals (watch pipes seen) infector (projectRoot project) (projectDirectory project) arguments (scenarioEnvironment scenario)

    watch :: Map.Map String StandInPipes -> IORef [ByteString] -> Interruptible -> IO ByteString
    watch pipes seen started = do
        action (Held started pipes seen) `onException` (signalProcess sigKILL (interruptibleProcess started) >> traverse_ endedWithin pipes)
        rest <- awaited "infector's standard error to end" (interruptibleDrain started)
        (<> rest) . Char8.unlines . reverse <$> readIORef seen

-- | The pipes of a held key.
pipesOf :: Held -> String -> IO StandInPipes
pipesOf held key = maybe (assertFailure ("expected pipes for " <> key)) pure (Map.lookup key (heldPipes held))

-- | Expects the run of this key to start before the wait's bound passes.
startsWithin :: Held -> String -> Assertion
startsWithin held key = do
    line <- startedWithin =<< pipesOf held key
    unless (line == Just key) (assertFailure ("expected the run of " <> key <> " to start, but its start line is " <> show line))

-- | A nonblocking read would block while a process still holds the liveness pipe for writing.
stillHeld :: Held -> String -> IO Bool
stillHeld held key = do
    pipes <- pipesOf held key
    bracket (openFd (pipesAlive pipes) ReadOnly defaultFileFlags{cloexec = True, nonBlock = True}) closeFd $ \reading ->
        either (\failure -> (Errno <$> ioe_errno failure) `elem` [Just eAGAIN, Just eWOULDBLOCK]) (const False) <$> try (allocaBytes 1 (\buffer -> fdReadBuf reading buffer 1))

{- | Releases the run of this key and expects its group to end.
The next line of a measured mutant must then name the key at the next position, so the lines follow the order in which the runs finished.
-}
finishes :: Held -> String -> Assertion
finishes held key = do
    pipes <- pipesOf held key
    pipesReleased pipes
    endedWithin pipes >>= assertBool ("expected the run of " <> key <> " to end once released")
    position <- (+ 1) . length . filter measured <$> readIORef (heldSeen held)
    line <- awaited ("the line of " <> key) next
    assertBool ("expected the line of " <> key <> " at position " <> show position <> ", but read " <> show line) (Char8.pack ("infector: [" <> show position <> "/") `ByteString.isPrefixOf` line && Char8.pack key `ByteString.isInfixOf` line)
  where
    measured :: ByteString -> Bool
    measured = ByteString.isPrefixOf "infector: ["

    next :: IO ByteString
    next = do
        line <- Char8.hGetLine (interruptibleError (heldStarted held))
        modifyIORef' (heldSeen held) (line :)
        if measured line then pure line else next

{- | The opening of a campaign with @--jobs 2@ on 'parallelScenario', where the runs of these three mutants wait for the test.
The first two start together, in the order of a serial campaign.
The second finishes while the first still waits, its record is then in the journal, and the third starts in its place.
A serial campaign starts the second only once the first ended, so the wait for the second's start passes its bound, and the case fails.
-}
openParallel :: Project -> Held -> String -> String -> String -> Assertion
openParallel project held first second third = do
    startsWithin held first
    stillHeld held first >>= assertBool ("expected the run of " <> first <> " to wait once it started")
    startsWithin held second
    waiting second
    finishes held second
    journalMutants project >>= (@?= [second])
    startsWithin held third
    waiting third
  where
    waiting :: String -> Assertion
    waiting other = stillHeld held first >>= assertBool ("expected the run of " <> first <> " to still wait when the run of " <> other <> " started")

-- | The events of the suite stand-ins in their order, each @start@ or @end@ with its value of @INFECTOR_ACTIVE@ or @baseline@ and its trace directory.
runEvents :: Project -> IO [(String, String, FilePath)]
runEvents project = do
    bytes <- expectedBytes (projectExpect project </> "events")
    pure (map event (lines (Text.unpack (decodeUtf8Lenient bytes))))
  where
    event :: String -> (String, String, FilePath)
    event line = case break (== ' ') line of
        (kind, rest) -> case break (== ' ') (drop 1 rest) of
            (key, trace) -> (kind, key, drop 1 trace)

{- | The most runs of the keys that the predicate takes which the events show at once.
It also gives each trace directory that a run of those keys took while another such run still used it.
-}
atOnce :: (String -> Bool) -> [(String, String, FilePath)] -> (Int, [FilePath])
atOnce counted = go [] (0, [])
  where
    go :: [FilePath] -> (Int, [FilePath]) -> [(String, String, FilePath)] -> (Int, [FilePath])
    go running found@(most, clashes) events = case events of
        (kind, key, trace) : rest
            | not (counted key) -> go running found rest
            | kind == "start" -> go (trace : running) (max most (length running + 1), [trace | trace `elem` running] <> clashes) rest
            | otherwise -> go (delete trace running) found rest
        [] -> found

{- | A campaign with @--jobs 2@ on 'parallelScenario', where the run of each mutant waits for the test.
After the opening, the third finishes, the fourth starts while the first still waits, and the first and then the fourth finish.
The report, the status, and each run's own trace and output match a serial campaign, and the log shows two concurrent baselines after the two isolated ones.
No two runs at once share a trace directory.
The test doesn't hold the concurrent baselines, so it shows their count but not their overlap.
A later campaign with @--jobs=3@ takes every record and runs only the two isolated baselines.
-}
parallelRuns :: FilePath -> Assertion
parallelRuns infector = withProject $ \project -> do
    (scenario, statuses, (first, second, third, fourth)) <- parallelScenario project "0"
    _ <- prepare infector project scenario
    let finished = [second, third, first, fourth]
    run <- heldCampaign infector project scenario (campaignArguments project <> ["--jobs", "2"]) [first, second, third, fourth] $ \held -> do
        openParallel project held first second third
        finishes held third
        startsWithin held fourth
        stillHeld held first >>= assertBool ("expected the run of " <> first <> " to still wait when the run of " <> fourth <> " started")
        finishes held first
        finishes held fourth
    completesWithReport (ExitFailure 1) run
    reportIs project ["layout-test"] statuses
    journalMutants project >>= (@?= finished)
    logOf project "layout-test" >>= (@?= replicate 4 "baseline" <> finished)
    events <- runEvents project
    take 4 [(kind, key) | (kind, key, _) <- events] @?= concat (replicate 2 [("start", "baseline"), ("end", "baseline")])
    atOnce (const True) events @?= (2, [])
    entries <- runsEntries project
    runId <- case entries of
        [one] -> pure one
        _ -> assertFailure ("expected one run, but found " <> show entries)
    for_ finished $ \digits -> do
        let directory = projectDirectory project </> "dist-infector/infector/runs" </> runId </> "mutants" </> digits </> "1"
        listDirectory (directory </> "trace") >>= (@?= [digits])
        expectedBytes (directory </> "stdout") >>= (@?= "suite output\n")
    resumed <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project <> ["--jobs=3"]) (scenarioEnvironment scenario)
    completesWithReport (ExitFailure 1) resumed
    reportIs project ["layout-test"] statuses
    assertBool (describeEnd resumed) ("infector: the journal decides 4 of the 4 mutants to measure\n" `ByteString.isInfixOf` runStandardError resumed)
    logOf project "layout-test" >>= (@?= replicate 4 "baseline" <> finished <> replicate 2 "baseline")

{- | The concurrent checks overlap and one fails.
Each mutant then runs alone and the report matches a serial campaign.
-}
interferingBaselines :: FilePath -> Assertion
interferingBaselines infector = withProject $ \project -> withStandInPipes (projectExpect project) "overlap" $ \_ -> do
    (scenario, statuses, _) <- parallelScenario project "alone"
    _ <- prepare infector project scenario
    run <- runInfector infector (projectRoot project) (projectDirectory project) (campaignArguments project <> ["--jobs=2"]) (scenarioEnvironment scenario)
    completesWithReport (ExitFailure 1) run
    reportIs project ["layout-test"] statuses
    baselines <- length . filter (== "baseline") <$> logOf project "layout-test"
    assertBool ("expected two isolated and two concurrent baselines, but the suite ran " <> show baselines) (baselines == 4)
    assertBool (describeEnd run) ("infector: checking 1 suite for interference with up to 2 runs at once\ninfector: running layout:test:layout-test alone after a failed interference check\n" `ByteString.isInfixOf` runStandardError run)
    events <- runEvents project
    atOnce (== "baseline") events @?= (2, [])
    fst (atOnce (/= "baseline") events) @?= 1
