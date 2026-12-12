{-# LANGUAGE OverloadedStrings #-}

{- | Whole campaigns of @infector run@ in the model world, at unit speed.
Each scenario runs the real program in a world that checks every request's assumptions, and compares the outcome, the requests, and the world at the end.
-}
module CampaignScenarioTests (campaignScenarioTests) where

import CampaignWorld (
    Entry (Directory, RegularFile, SymbolicLink, Unreadable),
    Event (DrewRandom, MadeDirectories, MadeNewDirectory, RanCabal, RanSuite, RemovedRuns, ResolvedPath, Wrote, WroteProgress),
    RunView (viewEnvironment, viewExecutable),
    SuiteAct (SuiteAct),
    World (worldCabal, worldClock, worldDeadlines, worldEntries, worldEnvironment, worldLog, worldRandom, worldRoot, worldSuites, worldUnwritable),
    WorldCabal (cabalCaptureExtras, cabalEnding, cabalOutputs, cabalRemoved, cabalSession, cabalSuites),
    cabalSpelling,
    interpret,
    (</>),
 )
import Control.Monad (void)
import Data.ByteString qualified as ByteString
import Data.Either (fromLeft, fromRight)
import Data.List (isInfixOf, isPrefixOf, sort, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.Core.BuildPlan (UnitId (UnitId), decodeBuildPlan)
import Infector.Core.CabalInvocation (CabalTestRequest (CabalTestRequest), cabalTestArguments, cabalTestCommands)
import Infector.Core.Campaign (packageShape)
import Infector.Core.CampaignFailure (
    CampaignFailure (
        AmbiguousPackageDescriptions,
        BaselineFailedIn,
        BuildFailedWithStatus,
        CabalDidNotStart,
        CabalKilledBy,
        CaptureFailed,
        CaptureWithRelativeExecutable,
        CaptureWithoutSuite,
        DuplicateCaptures,
        EnvironmentWithoutVariables,
        ForeignTracedName,
        MissingManifests,
        MissingPackageDescription,
        ModuleInternalError,
        PackageWithoutTestSuite,
        PathNotAbsolute,
        PathNotUnicode,
        RefusedSession,
        RunDirectoryExists,
        SuiteDidNotStart,
        SuiteWithoutCapture,
        UndecodablePlan,
        UnexpectedCaptureEntry,
        UnknownTracedMutant,
        UnreadableFile,
        UnresolvableCapture,
        UnusableRandomBytes,
        UnwritableFile
    ),
 )
import Infector.Core.CampaignProgram (Program, Step (DirectoryEntries, MakeDirectories, ReadFileBytes, RegularFilesBelow, RemoveRuns, RunCabal, RunSuite), request)
import Infector.Core.CaptureProtocol (RunId (RunId), cabalEnvironment, saltFromBytes, snapshotOf)
import Infector.Core.CaptureWrapper (CaptureDecision (WriteCapture), captureName, decideCapture)
import Infector.Core.CommandLine (UsageError (EmptyValue, MissingOption, MissingValue, NoCommand, RepeatedOption, ReportWithoutPath, UnexpectedArgument, UnitIdNotUnicode, UnknownCommand, UnknownOption, UnknownReportFormat))
import Infector.Core.EnvironmentChange (ResolutionFailure (StaleCapture))
import Infector.Core.ExitStatus (ExitStatus (BuildFailed, GatePassed, InconclusiveResults, UndetectedMutants))
import Infector.Core.Pipeline (RunOutcome (CampaignCompleted, CampaignStopped, UsageFailed), outcomeExit)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy))
import Infector.Core.Result (MutantStatus (Killed, NotActivated, Survived))
import Infector.Core.RunCampaign (runCampaign)
import Infector.Core.SuiteRun (SuiteRun (SuiteRun))
import Infector.Core.Workspace (BaselineOutputPaths (BaselineOutputPaths), baselineOutputPaths, gitignoreContent, runsDirectory)
import Infector.Protocol.Digest (renderDigest)
import Infector.Protocol.Manifest (Manifest (manifestOutcome, manifestSession), ModuleOutcome (InternalError), encodeManifest)
import Infector.Protocol.MutantIdentity (MutantId, parseSourcePath, renderMutantId)
import Infector.Protocol.Path (parseAbsolutePath)
import Infector.Protocol.Session (
    SessionRejection (UnrepresentablePath),
    encodeSession,
    session,
    sessionDigest,
 )
import LayoutProject (
    Fixture (fixtureIds, fixtureLayout, fixtureOther, fixtureRecords, fixtureRun, fixtureSession),
    actsOf,
    arguments,
    descriptionWith,
    doctestsExecutable,
    doctestsId,
    expectedReport,
    expectedReportWithRuns,
    fixture,
    layoutSource,
    layoutWorld,
    manifestOf,
    otherSource,
    planWith,
    root,
    runDirectoryOf,
    sessionFile,
    suiteArguments,
    suiteExecutable,
    suiteId,
    twoSuiteWorld,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

campaignScenarioTests :: TestTree
campaignScenarioTests =
    testGroup
        "campaign scenarios"
        [ testGroup
            "the model world"
            [ testCase "refuses cabal before the session file exists" cabalBeforeSession
            , testCase "refuses a suite run in a trace directory that an earlier run used, even an empty one, or that holds a name" reusedTraceDirectory
            , testCase "refuses a read of a path that no scenario put there" unknownRead
            , testCase "refuses a list of a directory that doesn't exist or is a regular file" missingListing
            , testCase "refuses a suite run whose trace directory differs from its INFECTOR_TRACE" mismatchedTrace
            , testCase "refuses a suite run with other arguments or another working directory than its capture" mismatchedRun
            , testCase "removes no entry for a run without one, and refuses a runs directory that doesn't exist" removalWithoutEntry
            , testCase "walks a link to a directory through its target and follows no link below it" linkedWalk
            ]
        , testGroup
            "completed campaigns"
            [ testCase "ends a campaign of a killed, a survived, a not-reached, and a not-activated mutant with the status 1 and the report" mixedCampaign
            , testCase "uses the longer elapsed baseline for each active run in either measurement order" baselineDeadlines
            , testCase "ends a campaign of killed mutants alone with the status 0" allKilled
            , testCase "ends a campaign of inconclusive results alone with the status 2" onlyInconclusive
            , testCase "completes an empty selection without any suite launches" noMutant
            , testCase "replays cabal's prepended segment and removed variable in every suite run" replay
            , testCase "removes the earlier run and keeps the session file's path in a second campaign" secondCampaign
            , testCase "removes an earlier run that is a regular file or a symbolic link, and leaves the link's target" earlierRunsOfAnyKind
            , testCase "writes a report with a relative path below the project root, the working directory" relativeReport
            , testCase "takes the sources of the directories ., ./src, and ../shared by their canonical paths" sourceDirectorySpellings
            , testCase "starts every suite and writes the report with the spelling that cabal started the suite with" spelledRuns
            , testCase "matches a bin-file that links to the executable that cabal started, which no lexical rule can do" linkedBinFile
            , testCase "ends a campaign whose capture names a relative executable with that failure, before any canonical path after cabal" relativeExecutable
            , testCase "writes once to two targets of one path after the join with the root, and twice to two paths of one file" samePathTargets
            ]
        , testGroup
            "two suites"
            [ testCase "stops at the first failed baseline before starting another suite" $ do
                values <- either assertFailure pure fixture
                let world = twoSuiteWorld values [(Nothing, SuiteAct [] (Just (ExitedWith 1)))] (actsOf values)
                (outcome, after) <- campaign world arguments
                case outcome of
                    CampaignStopped (BaselineFailedIn suite (ExitedWith 1) _ _) -> suite @?= doctestsId
                    _ -> assertFailure (show outcome)
                [viewExecutable view | RanSuite view _ _ <- worldLog after] @?= [cabalSpelling root doctestsExecutable]
            , testCase "decides not-activated from a witness in one suite and none in the other, and runs no suite after a kill or outside the reach" twoSuites
            ]
        , testGroup
            "progress"
            [ testCase "writes the phase lines before the baselines, each suite's line and the count after them, and each measured mutant's line after its run" measuredProgress
            , testCase "writes a mutant's line after its last run in two suites and before the next mutant's first run" twoSuiteProgress
            , testCase "writes only the line after cabal for a campaign that starts no suite" progressWithoutSuites
            , testCase "writes the phase lines before a baseline that fails" progressBeforeFailedBaseline
            ]
        , testGroup
            "failures"
            [ testCase "ends each usage error with the status 64 without a request" usageErrors
            , testCase "ends each failure of the project's shape with the status 5 without a cabal request" projectShape
            , testCase "ends a failed build with 4, cabal that didn't start with 5, and a failure marker with 5 beside cabal's status 0" cabalFailures
            , testCase "ends a campaign without an explicit plugin under a toolchain that the bundled plugin doesn't serve with 4, naming both, before cabal starts" unservedToolchain
            , testCase "ends a missing capture, a capture of another campaign, and a stray name in the capture directory with the status 5" captureFailures
            , testCase "ends two captures that spell one file differently as duplicates, and a capture of no suite's file as one without a suite" spelledCaptureFailures
            , testCase "ends a missing, a stale, and an internal-error manifest with the status 5" manifestFailures
            , testCase "ends a failed baseline with 3 and its output files, and a foreign traced name with 5" runFailures
            , testCase "ends a completed campaign whose report can't be written with the status 5" unwritableReport
            , testCase "writes to every report target after a failed write and names the first target that failed" everyReportTarget
            , testCase "ends a completed campaign whose report path names a directory with the status 5, and leaves the directory" reportOntoDirectory
            , testCase "ends a plan that doesn't decode, a session that the protocol refuses, and an environment without variables with the status 5" protocolFailures
            , testCase "refuses a root and a mutable file whose canonical paths aren't valid Unicode, naming each path" pathsNotUnicode
            , testCase "refuses a root and a mutable file whose canonical paths aren't absolute, naming each path" pathsNotAbsolute
            , testCase "asks for 16 random bytes and refuses an answer of fewer or more bytes with that count" randomBytes
            ]
        , testGroup
            "the project root"
            [ testCase "takes a symbolic link to a package description as the description, and never a directory named like one" rootEntries
            , testCase "ends a campaign whose run directory already exists with the status 5 before cabal starts" existingRunDirectory
            , testCase "names a mutable source, a capture, a failure marker, and the plan that can't be read, a linked source by its canonical path, and never a missing manifest" unreadableFiles
            , testCase "counts a manifest that can't be read as one that doesn't decode, which the missing manifests name" unreadableManifest
            , testCase "never follows a symbolic link below the build directory to a manifest" linkedManifest
            , testCase "ends a baseline and a mutant's run that didn't start with the status 5, naming the suite and its executable" suitesThatDidNotStart
            , testCase "takes a missing working directory and an output file that can't be created as a suite that didn't start" failuresBeforeTheProcess
            , testCase "ends a campaign whose .gitignore or session file can't be written with the status 5 before cabal starts" unwritableWorkspace
            , testCase "runs cabal twice after the dry run for a package with an internal library, both times with the same wrapper flag, and completes the campaign" internalLibraryRuns
            ]
        ]

-- | The outcome of the program in the world, which fails the test when the world refuses a request.
campaign :: World -> [String] -> IO (RunOutcome, World)
campaign world campaignArguments = either assertFailure pure (interpret world (runCampaign ':' campaignArguments))

-- | The outcome of a campaign that stops with this failure.
stopped :: CampaignFailure -> RunOutcome
stopped = CampaignStopped

withCabal :: (WorldCabal -> WorldCabal) -> World -> World
withCabal change world = world{worldCabal = change (worldCabal world)}

-- | The world with this entry at this path, or without the path.
withEntry :: FilePath -> Maybe Entry -> World -> World
withEntry path entry world = world{worldEntries = Map.alter (const entry) path (worldEntries world)}

-- | The world whose cabal leaves this entry below the build directory, or nothing there.
withOutput :: FilePath -> Maybe Entry -> World -> World
withOutput path entry = withCabal (\cabal -> cabal{cabalOutputs = [(other, kept) | (other, kept) <- cabalOutputs cabal, other /= path] <> [(path, new) | Just new <- [entry]]})

withActs :: FilePath -> [(Maybe String, SuiteAct)] -> World -> World
withActs executable acts world = world{worldSuites = Map.insert executable acts (worldSuites world)}

ranCabal :: World -> Bool
ranCabal world = not (null [() | RanCabal{} <- worldLog world])

-- | Whether the log holds no request that changes the file system or starts a process, so the project stays without @dist-infector@.
changedNothing :: World -> Bool
changedNothing world = null [() | event <- worldLog world, changes event]
  where
    changes :: Event -> Bool
    changes event = case event of
        MadeDirectories _ -> True
        MadeNewDirectory _ _ -> True
        RemovedRuns _ _ -> True
        Wrote{} -> True
        RanCabal{} -> True
        RanSuite{} -> True
        _ -> False

digits :: MutantId -> String
digits = Text.unpack . renderMutantId

-- | The four mutant ids of the fixture: killed, survived, not reached, and not activated.
mutantIds :: Fixture -> IO (MutantId, MutantId, MutantId, MutantId)
mutantIds values = case fixtureIds values of
    [killed, survived, notReached, notActivated] -> pure (killed, survived, notReached, notActivated)
    _ -> assertFailure "expected four mutants"

cabalBeforeSession :: Assertion
cabalBeforeSession = do
    values <- either assertFailure pure fixture
    let program :: Program ()
        program = void $ request (RunCabal (cabalTestArguments (CabalTestRequest (root </> "dist-infector") "/work/db" (UnitId "x") (sessionFile values) "/work/bin/infector" [])) Map.empty root id)
    assertRefused "the session file doesn't exist" (interpret (layoutWorld values) program)

reusedTraceDirectory :: Assertion
reusedTraceDirectory = do
    values <- either assertFailure pure fixture
    (killed, _, _, notActivated) <- mutantIds values
    let trace = runDirectoryOf values </> "trace"
        runOf mutant = SuiteRun suiteExecutable suiteArguments root (Map.fromList [("INFECTOR_TRACE", trace), ("INFECTOR_ACTIVE", digits mutant)]) trace
        -- Two runs in one trace directory, the first of this mutant.
        twice :: MutantId -> Program ()
        twice mutant = do
            request (MakeDirectories [trace] ())
            _ <- request (RunSuite (runOf mutant) (trace <> ".stdout") (trace <> ".stderr") id)
            void $ request (RunSuite (runOf killed) (trace <> ".stdout") (trace <> ".stderr") id)
        stray :: Program ()
        stray = do
            request (MakeDirectories [trace] ())
            void $ request (RunSuite (runOf killed) (trace <> ".stdout") (trace <> ".stderr") id)
    -- The run of the not-activated mutant leaves its trace directory empty, and the world still refuses the second run there.
    mapM_ (assertRefused "an earlier suite run used" . interpret (layoutWorld values) . twice) [killed, notActivated]
    assertRefused "isn't empty when its suite starts" (interpret (withEntry (trace </> "stray") (Just (RegularFile "")) (layoutWorld values)) stray)

-- | A removal that names a run without an entry succeeds and changes no entry, and a removal from a runs directory that doesn't exist is a refusal.
removalWithoutEntry :: Assertion
removalWithoutEntry = do
    values <- either assertFailure pure fixture
    let runs = runsDirectory root
        removal :: Program ()
        removal = request (RemoveRuns runs [fixtureRun values] ())
        world = layoutWorld values
        withRuns = foldr (\path -> withEntry path (Just Directory)) world [root </> "dist-infector", root </> "dist-infector/infector", runs]
    after <- either assertFailure (pure . snd) (interpret withRuns removal)
    worldEntries after @?= worldEntries withRuns
    assertRefused "remove runs from" (interpret world removal)

{- | A walk of a link to a directory with four entries below it.
They're a file, a file in a subdirectory, a link to a file, and a link to another directory with a file.
The walk gives the two files through the link's path and nothing through the links below it.
-}
linkedWalk :: Assertion
linkedWalk = do
    values <- either assertFailure pure fixture
    let entries :: [(FilePath, Entry)]
        entries =
            [ ("/work/real", Directory)
            , ("/work/real/a.json", RegularFile "a")
            , ("/work/real/sub", Directory)
            , ("/work/real/sub/b.json", RegularFile "b")
            , ("/work/real/sub/linked.json", SymbolicLink "/work/real/a.json")
            , ("/work/real/elsewhere", SymbolicLink "/work/other")
            , ("/work/other", Directory)
            , ("/work/other/c.json", RegularFile "c")
            , ("/work/link", SymbolicLink "/work/real")
            ]
        world = foldr (\(path, entry) -> withEntry path (Just entry)) (layoutWorld values) entries
    walked <- either assertFailure (pure . fst) (interpret world (request (RegularFilesBelow "/work/link" id)))
    sort walked @?= ["/work/link/a.json", "/work/link/sub/b.json"]

unknownRead :: Assertion
unknownRead = do
    values <- either assertFailure pure fixture
    assertRefused "which no scenario put there" (interpret (layoutWorld values) (void $ request (ReadFileBytes (root </> "missing.hs") id)))

mismatchedRun :: Assertion
mismatchedRun = do
    values <- either assertFailure pure fixture
    let trace = runDirectoryOf values </> "trace"
        runWith arguments' directory = SuiteRun suiteExecutable arguments' directory (Map.fromList [("INFECTOR_TRACE", trace)]) trace
        programOf :: SuiteRun -> Program ()
        programOf suiteRun = do
            request (MakeDirectories [trace] ())
            void $ request (RunSuite suiteRun (trace <> ".stdout") (trace <> ".stderr") id)
    mapM_ (assertRefused "other arguments or another working directory" . interpret (layoutWorld values) . programOf) [runWith (suiteArguments <> ["--extra"]) root, runWith suiteArguments "/work"]

mismatchedTrace :: Assertion
mismatchedTrace = do
    values <- either assertFailure pure fixture
    let trace = runDirectoryOf values </> "trace"
        suiteRun = SuiteRun suiteExecutable suiteArguments root (Map.fromList [("INFECTOR_TRACE", trace)]) (trace <> "-other")
        program :: Program ()
        program = do
            request (MakeDirectories [trace, trace <> "-other"] ())
            void $ request (RunSuite suiteRun (trace <> ".stdout") (trace <> ".stderr") id)
    assertRefused "differs from its INFECTOR_TRACE" (interpret (layoutWorld values) program)

missingListing :: Assertion
missingListing = do
    values <- either assertFailure pure fixture
    mapM_ (\path -> assertRefused "list the entries of" (interpret (layoutWorld values) (void $ request (DirectoryEntries path id)))) [root </> "dist-infector/infector/runs", root </> "README.md"]

assertRefused :: String -> Either String a -> Assertion
assertRefused expected result = case result of
    Left message -> assertBool ("expected a refusal that says " <> show expected <> ", but got " <> show message) (expected `isInfixOf` message)
    Right _ -> assertFailure ("expected the world to refuse the program with " <> show expected)

-- | The default project, whose four mutants each end with another status.
mixedCampaign :: Assertion
mixedCampaign = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReport values))
    [cabalArguments | RanCabal cabalArguments _ _ <- reverse (worldLog world)]
        @?= [snd (cabalTestCommands (Just "/toolchain/libHSinfector-plugin.so") (CabalTestRequest (root </> "dist-infector") "/work/db" (UnitId "infector-plugin-0-inplace") (sessionFile values) "/work/bin/infector" ["--project-dir=."]))]
    [Map.lookup path (worldEntries world) | path <- [root </> "dist-infector/.gitignore", sessionFile values]]
        @?= [Just (RegularFile gitignoreContent), Just (RegularFile (fixtureSession values))]
    length [() | RanSuite{} <- worldLog world] @?= 5
    -- The first run in a project without a workspace has no earlier run, so it asks for no removal at all.
    [() | RemovedRuns{} <- worldLog world] @?= []

baselineDeadlines :: Assertion
baselineDeadlines = do
    values <- either assertFailure pure fixture
    let check readings = do
            (_, result) <- campaign (layoutWorld values){worldClock = map (* 1000000000) readings} arguments
            (worldClock result, worldDeadlines result) @?= ([], replicate 3 12000000)
    mapM_ check [[40, 44, 80, 82], [40, 42, 80, 84]]

allKilled :: Assertion
allKilled = do
    values <- either assertFailure pure fixture
    let names = map digits (fixtureIds values)
    (outcome, _) <- campaign (withActs suiteExecutable ((Nothing, SuiteAct names (Just (ExitedWith 0))) : [(Just name, SuiteAct [name] (Just (ExitedWith 1))) | name <- names]) (layoutWorld values)) arguments
    snd (outcomeExit outcome) @?= GatePassed

onlyInconclusive :: Assertion
onlyInconclusive = do
    values <- either assertFailure pure fixture
    let names = map digits (fixtureIds values)
    (outcome, _) <- campaign (withActs suiteExecutable ((Nothing, SuiteAct names (Just (ExitedWith 0))) : [(Just name, SuiteAct [] (Just (ExitedWith 0))) | name <- names]) (layoutWorld values)) arguments
    snd (outcomeExit outcome) @?= InconclusiveResults

noMutant :: Assertion
noMutant = do
    values <- either assertFailure pure fixture
    let world =
            withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 0)))] $
                withOutput "build/layout-0/build/Layout.infector.json" (Just (RegularFile (encodeManifest (manifestOf values (fixtureLayout values) "Layout" layoutSource [])))) (layoutWorld values)
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= GatePassed
    fst (outcomeExit outcome) @?= ["infector: 0 mutants selected"]
    [() | RanSuite{} <- worldLog after] @?= []

replay :: Assertion
replay = do
    values <- either assertFailure pure fixture
    (_, world) <- campaign (layoutWorld values) arguments
    let environments = [viewEnvironment view | RanSuite view _ _ <- worldLog world]
    length environments @?= 5
    [ (maybe False ((root </> "dist-infector/bin:") `isPrefixOf`) (lookup "PATH" environment), lookup "LANG" environment, lookup "HASKELL_DIST_DIR" environment)
      | environment <- environments
      ]
        @?= replicate 5 (True, Nothing, Just (root </> "dist-infector/build/layout-0"))

secondCampaign :: Assertion
secondCampaign = do
    values <- either assertFailure pure fixture
    (first, afterFirst) <- campaign (layoutWorld values) arguments
    (second, afterSecond) <- campaign afterFirst{worldLog = []} arguments
    case (first, [path | MadeNewDirectory path True <- worldLog afterSecond]) of
        (CampaignCompleted counts messages, [directory]) -> do
            assertBool "the second campaign has its own directory" (directory /= runDirectoryOf values)
            second @?= CampaignCompleted counts (map (Text.replace (Text.pack (runDirectoryOf values)) (Text.pack directory)) messages)
        _ -> assertFailure "expected a completed campaign and one new run directory"
    let RunId firstRun = fixtureRun values
    [removal | removal@RemovedRuns{} <- worldLog afterSecond] @?= [RemovedRuns (runsDirectory root) [Text.unpack (renderDigest firstRun)]]
    [path | Wrote path _ _ <- worldLog afterSecond, path == sessionFile values] @?= [sessionFile values]
    Map.member (runDirectoryOf values) (worldEntries afterSecond) @?= False

{- | An earlier run that's a regular file, and one that's a symbolic link to a directory with a file below it.
The campaign removes both entries and leaves the link's target with everything below it.
-}
earlierRunsOfAnyKind :: Assertion
earlierRunsOfAnyKind = do
    values <- either assertFailure pure fixture
    let runs = runsDirectory root
        target = "/work/kept" :: FilePath
        entries =
            [ (root </> "dist-infector", Directory)
            , (root </> "dist-infector/infector", Directory)
            , (runs, Directory)
            , (runs </> fileRun, RegularFile "run\n")
            , (runs </> linkRun, SymbolicLink target)
            , (target, Directory)
            , (target </> "captures", Directory)
            , (target </> "captures/kept.json", RegularFile "{}")
            ]
        world = foldr (\(path, entry) -> withEntry path (Just entry)) (layoutWorld values) entries
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    [names | RemovedRuns _ names <- worldLog after] @?= [[fileRun, linkRun]]
    [Map.lookup path (worldEntries after) | path <- [runs </> fileRun, runs </> linkRun, target, target </> "captures", target </> "captures/kept.json"]]
        @?= [Nothing, Nothing, Just Directory, Just Directory, Just (RegularFile "{}")]
  where
    fileRun :: FilePath
    fileRun = "0123456789abcdef"

    linkRun :: FilePath
    linkRun = "fedcba9876543210"

{- | A library whose source directories are @.@, @./src@, and @../shared@, with one module in each.
The program asks for the canonical path of each file in its own spelling, and the canonical paths make the session.
Cabal checks that session, and the campaign completes without mutants.
-}
sourceDirectorySpellings :: Assertion
sourceDirectorySpellings = do
    values <- either assertFailure pure fixture
    let shared = "/work/shared" :: FilePath
        sources :: [(FilePath, FilePath, Text.Text, ByteString.ByteString)]
        sources =
            [ ("Top.hs", root </> "Top.hs", "Top", "module Top where\n")
            , ("src/Layout.hs", root </> "src/Layout.hs", "Layout", layoutSource)
            , ("../shared/Shared.hs", shared </> "Shared.hs", "Shared", "module Shared where\n")
            ]
        description =
            encodeUtf8 . Text.unlines $
                [ "cabal-version: 3.0"
                , "name: layout"
                , "version: 0"
                , "library"
                , "  exposed-modules: Top Layout Shared"
                , "  hs-source-dirs: . ./src ../shared"
                , "  build-depends: base"
                , "  default-language: Haskell2010"
                , "test-suite layout-test"
                , "  type: exitcode-stdio-1.0"
                , "  main-is: Main.hs"
                , "  hs-source-dirs: test"
                , "  build-depends: base, layout"
                , "  default-language: Haskell2010"
                ]
    rootPath <- maybe (assertFailure "expected an absolute root") pure (parseAbsolutePath (Text.pack root))
    files <- traverse (\(_, canonical, _, _) -> maybe (assertFailure "expected an absolute source") pure (parseAbsolutePath (Text.pack canonical))) sources
    encoded <- either (assertFailure . show) (pure . encodeSession) (session rootPath (Set.fromList files))
    manifests <-
        traverse
            ( \(relative, _, name, bytes) -> do
                path <- either (assertFailure . show) pure (parseSourcePath (Text.pack relative))
                pure ("build/layout-0/build/" <> Text.unpack name <> ".infector.json", RegularFile (encodeManifest ((manifestOf values path name bytes []){manifestSession = sessionDigest encoded})))
            )
            sources
    let entries = [(root </> "layout.cabal", RegularFile description), (shared, Directory)] <> [(canonical, RegularFile bytes) | (_, canonical, _, bytes) <- sources]
        world =
            withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 0)))]
                . withCabal (\cabal -> cabal{cabalSession = encoded, cabalOutputs = ("cache/plan.json", RegularFile (planWith [("layout-test", suiteExecutable)])) : ("build/layout-test/layout-test", RegularFile "suite executable\n") : manifests})
                $ foldr (\(path, entry) -> withEntry path (Just entry)) (layoutWorld values) entries
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= GatePassed
    [path | ResolvedPath path <- takeWhile (not . isCabal) (reverse (worldLog after))] @?= [root </> "../shared/Shared.hs", root </> "./src/Layout.hs", root </> "Top.hs"]

{- | The world's cabal starts each suite spelled with @/./@ after the package's directory, as the real cabal does, while the plan keeps the plain @bin-file@.
The campaign completes, and every run of the suite and the report hold cabal's spelling.
-}
spelledRuns :: Assertion
spelledRuns = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    let executables = [viewExecutable view | RanSuite view _ _ <- worldLog world]
    (null executables, filter (/= cabalSpelling root suiteExecutable) executables) @?= (False, [])
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReport values))

{- | A plan whose @bin-file@ is a symbolic link to the suite's executable, while cabal starts the executable itself.
The two paths name one file only through the link, so only a match by canonical path completes the campaign.
The runs and the report keep cabal's spelling of the executable, and never the link.
-}
linkedBinFile :: Assertion
linkedBinFile = do
    values <- either assertFailure pure fixture
    let link :: FilePath
        link = "/work/links/layout-test"
        linked =
            withOutput "cache/plan.json" (Just (RegularFile (planWith [("layout-test", link)])))
                . withEntry "/work/links" (Just Directory)
                . withEntry link (Just (SymbolicLink suiteExecutable))
    (outcome, world) <- campaign (linked (layoutWorld values)) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    let executables = [viewExecutable view | RanSuite view _ _ <- worldLog world]
    (null executables, filter (/= cabalSpelling root suiteExecutable) executables) @?= (False, [])
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReport values))

{- | Cabal passes the suite's executable as a relative path, from the package's directory, which is the capture's working directory.
The campaign ends with the failure of a capture with a relative executable, which names the capture file and the executable.
The program decides that failure before it asks for any canonical path after cabal, so no such request reaches the world.
-}
relativeExecutable :: Assertion
relativeExecutable = do
    values <- either assertFailure pure fixture
    let relative :: FilePath
        relative = "dist-infector/build/layout-test/layout-test"
        world = withCabal (\cabal -> cabal{cabalSuites = [(relative, options, package) | (_, options, package) <- cabalSuites cabal]}) (layoutWorld values)
    (outcome, after) <- campaign world arguments
    outcome @?= stopped (CaptureWithRelativeExecutable (runDirectoryOf values </> "captures" </> captureName relative <> ".json") (Text.pack relative))
    [path | ResolvedPath path <- dropWhile (not . isCabal) (reverse (worldLog after))] @?= []

-- | Whether an event is the request that runs cabal.
isCabal :: Event -> Bool
isCabal event = case event of
    RanCabal{} -> True
    _ -> False

-- | A report whose path on the command line is relative, which names a file below the project root.
relativeReport :: Assertion
relativeReport = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) (take 6 arguments <> ["json=report.json"])
    snd (outcomeExit outcome) @?= UndetectedMutants
    Map.lookup (root </> "report.json") (worldEntries world) @?= Just (RegularFile (expectedReport values))

twoSuites :: Assertion
twoSuites = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    (outcome, world) <- campaign (twoSuiteScenario values) arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    [ (suiteOf (viewExecutable view), active)
      | RanSuite view _ _ <- reverse (worldLog world)
      , Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]
      ]
        @?= concat [runs | (_, runs) <- sortOn fst [(killed, [(doctestsId, digits killed)]), (survived, [(suiteId, digits survived)]), (notActivated, [(doctestsId, digits notActivated), (suiteId, digits notActivated)])]]
    Map.lookup "/work/report.json" (worldEntries world) @?= Just (RegularFile (expectedReportWithRuns values [(doctestsId, doctestsExecutable), (suiteId, suiteExecutable)] [[(doctestsId, Killed)], [(suiteId, Survived)], [], [(doctestsId, Survived), (suiteId, NotActivated)]]))

{- | The project of two suites where the killed mutant fails in the first suite, the survived mutant runs only in the second, and the not-activated mutant passes in both.
The not-activated mutant leaves a witness only in the first suite, so it runs in both.
-}
twoSuiteScenario :: Fixture -> World
twoSuiteScenario values = case map digits (fixtureIds values) of
    [killed, survived, _, notActivated] ->
        twoSuiteWorld
            values
            [ (Nothing, SuiteAct [killed, notActivated] (Just (ExitedWith 0)))
            , (Just killed, SuiteAct [killed] (Just (ExitedWith 1)))
            , (Just notActivated, SuiteAct [notActivated] (Just (ExitedWith 0)))
            ]
            [ (Nothing, SuiteAct [killed, survived, notActivated] (Just (ExitedWith 0)))
            , (Just killed, SuiteAct [killed] (Just (ExitedWith 1)))
            , (Just survived, SuiteAct [survived] (Just (ExitedWith 0)))
            , (Just notActivated, SuiteAct [] (Just (ExitedWith 0)))
            ]
    _ -> twoSuiteWorld values [] []

-- | The id of the suite with this executable in the project of two suites.
suiteOf :: FilePath -> Text
suiteOf executable = if executable == cabalSpelling root doctestsExecutable then doctestsId else suiteId

{- | The cabal runs, the suite runs, and the lines written while the campaign ran, in their order.
A suite run shows its suite's id and its active mutant, and a baseline run shows only its suite's id.
-}
progressLog :: World -> [Text]
progressLog world = concatMap shown (reverse (worldLog world))
  where
    shown :: Event -> [Text]
    shown event = case event of
        RanCabal{} -> ["cabal"]
        RanSuite view _ _ -> [Text.unwords (("run " <> suiteOf (viewExecutable view)) : [Text.pack active | Just active <- [lookup "INFECTOR_ACTIVE" (viewEnvironment view)]])]
        WroteProgress written -> written
        _ -> []

{- | The default project with clock readings, whose baselines take 4 and 2 seconds.
Each measured mutant reads the clock before its first run and at its decision.
Their times are thus 0.25, 1.04, and 15.05 seconds in the ascending order of their ids.
-}
measuredProgress :: Assertion
measuredProgress = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    let readings :: [Integer]
        readings = map (* 1000000000) [40, 44, 80, 82] <> [100000000000, 100250000000, 200000000000, 201040000000, 300000000000, 315050000000]
        measured :: [(MutantId, Text, Text)]
        measured = sortOn (\(mutant, _, _) -> mutant) [(killed, "killed", "3"), (survived, "survived", "5"), (notActivated, "not-activated", "9")]
    (outcome, world) <- campaign (layoutWorld values){worldClock = readings} arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    worldClock world @?= []
    progressLog world
        @?= [ "cabal"
            , "infector: checking the build's mutants"
            , "infector: running 1 suite twice without a mutation"
            , "run layout:test:layout-test"
            , "run layout:test:layout-test"
            , "infector: baseline layout:test:layout-test 4.0 s, deadline 12.0 s"
            , "infector: 4 mutants selected: 3 to measure, 1 not-reached"
            ]
            <> concat
                [ ["run layout:test:layout-test " <> renderMutantId mutant, "infector: [" <> position <> "/3] " <> status <> " src/Layout.hs:" <> line <> ":9 " <> renderMutantId mutant <> " " <> time]
                | (position, (mutant, status, line), time) <- zip3 ["1", "2", "3"] measured ["0.3 s", "1.0 s", "15.1 s"]
                ]

{- | The project of two suites, whose first suite's baselines take 1 and 1.5 seconds and whose second suite's take 2 and 1 seconds.
The mutants' clock readings fall back to the length of the log, so each mutant's time rounds to zero.
-}
twoSuiteProgress :: Assertion
twoSuiteProgress = do
    values <- either assertFailure pure fixture
    (killed, survived, _, notActivated) <- mutantIds values
    let readings :: [Integer]
        readings = [10000000000, 11000000000, 20000000000, 22000000000, 30000000000, 31500000000, 40000000000, 41000000000]
        measured :: [(MutantId, [Text], Text, Text)]
        measured = sortOn (\(mutant, _, _, _) -> mutant) [(killed, [doctestsId], "killed", "3"), (survived, [suiteId], "survived", "5"), (notActivated, [doctestsId, suiteId], "not-activated", "9")]
    (outcome, world) <- campaign (twoSuiteScenario values){worldClock = readings} arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    progressLog world
        @?= [ "cabal"
            , "infector: checking the build's mutants"
            , "infector: running 2 suites twice without a mutation"
            , "run layout:test:layout-doctests"
            , "run layout:test:layout-test"
            , "run layout:test:layout-doctests"
            , "run layout:test:layout-test"
            , "infector: baseline layout:test:layout-doctests 1.5 s, deadline 5.0 s"
            , "infector: baseline layout:test:layout-test 2.0 s, deadline 6.0 s"
            , "infector: 4 mutants selected: 3 to measure, 1 not-reached"
            ]
            <> concat
                [ ["run " <> suite <> " " <> renderMutantId mutant | suite <- suites]
                    <> ["infector: [" <> position <> "/3] " <> status <> " src/Layout.hs:" <> line <> ":9 " <> renderMutantId mutant <> " 0.0 s"]
                | (position, (mutant, suites, status, line)) <- zip ["1", "2", "3"] measured
                ]

-- | A campaign without a selected mutant runs no baseline, so it writes no line after the first.
progressWithoutSuites :: Assertion
progressWithoutSuites = do
    values <- either assertFailure pure fixture
    let world = withOutput "build/layout-0/build/Layout.infector.json" (Just (RegularFile (encodeManifest (manifestOf values (fixtureLayout values) "Layout" layoutSource [])))) (layoutWorld values)
    (outcome, after) <- campaign world arguments
    fst (outcomeExit outcome) @?= ["infector: 0 mutants selected"]
    progressLog after @?= ["cabal", "infector: checking the build's mutants"]

-- | A baseline that fails ends the run after the phase lines and before any suite's line.
progressBeforeFailedBaseline :: Assertion
progressBeforeFailedBaseline = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 1)))] (layoutWorld values)) arguments
    case outcome of
        CampaignStopped (BaselineFailedIn suite (ExitedWith 1) _ _) -> suite @?= suiteId
        _ -> assertFailure (show outcome)
    progressLog world @?= ["cabal", "infector: checking the build's mutants", "infector: running 1 suite twice without a mutation", "run layout:test:layout-test"]

usageErrors :: Assertion
usageErrors = do
    values <- either assertFailure pure fixture
    results <- traverse (\(campaignArguments, _) -> campaign (layoutWorld values) campaignArguments) cases
    [(outcome, worldLog world) | (outcome, world) <- results] @?= [(UsageFailed failure, []) | (_, failure) <- cases]
  where
    complete :: [String]
    complete = ["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "infector-plugin-0-inplace"]

    cases :: [([String], UsageError)]
    cases =
        [ ([], NoCommand)
        , (["check"], UnknownCommand "check")
        , (complete <> ["--verbose"], UnknownOption "--verbose")
        , (["run", "--plugin-package-db", "/work/db", "--plugin-unit-id"], MissingValue "--plugin-unit-id")
        , (["run", "--plugin-package-db", "", "--plugin-unit-id", "x"], EmptyValue "--plugin-package-db")
        , (["run", "--plugin-unit-id", "x"], MissingOption "--plugin-package-db")
        , (complete <> ["--plugin-unit-id", "y"], RepeatedOption "--plugin-unit-id")
        , (complete <> ["--report", "html=/work/r.html"], UnknownReportFormat "html=/work/r.html")
        , (complete <> ["--report", "json"], ReportWithoutPath "json")
        , (complete <> ["extra"], UnexpectedArgument "extra")
        , (["run", "--plugin-package-db", "/work/db", "--plugin-unit-id", "x\xDCFF"], UnitIdNotUnicode)
        ]

projectShape :: Assertion
projectShape = do
    values <- either assertFailure pure fixture
    let description = root </> "layout.cabal"
        broken = "cabal-version: 3.0\nname layout\n" :: ByteString.ByteString
        cases =
            [ (withEntry description Nothing, MissingPackageDescription)
            , (withEntry (root </> "other.cabal") (Just (RegularFile (descriptionWith ["layout-test"]))), AmbiguousPackageDescriptions ["layout.cabal", "other.cabal"])
            , (withEntry (root </> ".cabal") (Just (RegularFile (descriptionWith ["layout-test"]))) . withEntry description Nothing, MissingPackageDescription)
            , (withEntry description (Just (RegularFile (descriptionWith []))), PackageWithoutTestSuite description)
            , (withEntry description (Just Unreadable), UnreadableFile description)
            , (withEntry description (Just (RegularFile broken)), fromLeft MissingPackageDescription (packageShape description broken))
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    [(outcome, changedNothing world) | (outcome, world) <- results] @?= [(stopped failure, True) | (_, failure) <- cases]

cabalFailures :: Assertion
cabalFailures = do
    values <- either assertFailure pure fixture
    let cases =
            [ (withCabal (\cabal -> cabal{cabalEnding = Just (ExitedWith 1)}), BuildFailedWithStatus 1)
            , (withCabal (\cabal -> cabal{cabalEnding = Just (KilledBy 9)}), CabalKilledBy 9)
            , (withCabal (\cabal -> cabal{cabalEnding = Nothing}), CabalDidNotStart)
            , (withCabal (\cabal -> cabal{cabalRemoved = Just "INFECTOR_CAPTURE_SALT"}), CaptureFailed ["missing-salt"])
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

-- | The model world's cabal reports GHC 9.8.4 with cabal-install 3.18.2.0, which only an explicit plugin can serve.
unservedToolchain :: Assertion
unservedToolchain = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (layoutWorld values) ["run", "--report", "json=/work/report.json"]
    (outcomeExit outcome, ranCabal world)
        @?= ( (["infector: can't load the compiler plugin: the bundled plugin requires GHC 9.10, 9.12, or 9.14 with cabal-install 3.16 (3.16.1.0 or later) or 3.18, but the campaign found ghc-9.8.4 with cabal-install 3.18.2.0"], BuildFailed)
            , False
            )

captureFailures :: Assertion
captureFailures = do
    values <- either assertFailure pure fixture
    otherSalt <- maybe (assertFailure "16 bytes make no salt") pure (saltFromBytes (ByteString.pack [101 .. 116]))
    let captures = runDirectoryOf values </> "captures"
        name = captureName suiteExecutable <> ".json"
        foreignEnvironment = fromRight Map.empty (cabalEnvironment ':' otherSalt captures (snapshotOf (worldEnvironment (layoutWorld values))))
    staleBytes <- case decideCapture ':' (Map.toList foreignEnvironment) [suiteExecutable] root of
        WriteCapture _ bytes -> pure bytes
        other -> assertFailure ("expected a capture of another campaign, but got " <> show other)
    let cases =
            [ (withCabal (\cabal -> cabal{cabalSuites = []}), SuiteWithoutCapture suiteId)
            , (withCabal (\cabal -> cabal{cabalSuites = [], cabalCaptureExtras = [(name, RegularFile staleBytes)]}), UnresolvableCapture (captures </> name) StaleCapture)
            , (withCabal (\cabal -> cabal{cabalCaptureExtras = [("notes.txt", RegularFile "")]}), UnexpectedCaptureEntry "notes.txt")
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

{- | Two captures of the suite's one file, the second spelled from @/work@ through another @/./@, end as duplicates under the canonical path.
A capture of another executable that no suite's @bin-file@ names ends as a capture without a suite.
-}
spelledCaptureFailures :: Assertion
spelledCaptureFailures = do
    values <- either assertFailure pure fixture
    let captures = runDirectoryOf values </> "captures"
        other = root </> "dist-infector/build/other/other"
        nameOf :: FilePath -> FilePath -> FilePath
        nameOf package executable = captures </> captureName (cabalSpelling package executable) <> ".json"
        cases =
            [ (withCabal (\cabal -> cabal{cabalSuites = cabalSuites cabal <> [(suiteExecutable, suiteArguments, "/work")]}), DuplicateCaptures suiteExecutable (sort [nameOf root suiteExecutable, nameOf "/work" suiteExecutable]))
            , (withOutput "build/other/other" (Just (RegularFile "other executable\n")) . withCabal (\cabal -> cabal{cabalSuites = cabalSuites cabal <> [(other, [], root)]}), CaptureWithoutSuite (nameOf root other))
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

manifestFailures :: Assertion
manifestFailures = do
    values <- either assertFailure pure fixture
    let otherPath = "build/layout-0/build/Other.infector.json" :: FilePath
        layoutPath = "build/layout-0/build/Layout.infector.json" :: FilePath
        otherManifest = manifestOf values (fixtureOther values) "Other" otherSource []
        layoutManifest = manifestOf values (fixtureLayout values) "Layout" layoutSource (map fst (fixtureRecords values))
        cases =
            [ (withOutput otherPath Nothing, MissingManifests ((fixtureOther values, []) :| []) [])
            , (withOutput otherPath (Just (RegularFile (encodeManifest otherManifest{manifestSession = sessionDigest "another session"}))), MissingManifests ((fixtureOther values, [root </> "dist-infector" </> otherPath]) :| []) [])
            , (withOutput layoutPath (Just (RegularFile (encodeManifest layoutManifest{manifestOutcome = InternalError "panic"}))), ModuleInternalError (fixtureLayout values) "panic")
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

runFailures :: Assertion
runFailures = do
    values <- either assertFailure pure fixture
    (killed, _, _, _) <- mutantIds values
    let BaselineOutputPaths standardOutput standardError = baselineOutputPaths (runDirectoryOf values) 1
        baselineActs = [(Nothing, SuiteAct (map digits (fixtureIds values)) (Just (ExitedWith 0)))] :: [(Maybe String, SuiteAct)]
        cases =
            [ (withActs suiteExecutable [(Nothing, SuiteAct [] (Just (ExitedWith 1)))], BaselineFailedIn suiteId (ExitedWith 1) standardOutput standardError)
            , (withActs suiteExecutable [(Nothing, SuiteAct ["fedcba9876543210"] (Just (ExitedWith 0)))], UnknownTracedMutant suiteId "fedcba9876543210")
            ,
                ( withActs suiteExecutable (baselineActs <> [(Just (digits mutant), SuiteAct (if mutant == killed then [digits mutant, "zz"] else []) (Just (ExitedWith 1))) | mutant <- fixtureIds values])
                , ForeignTracedName killed suiteId "zz"
                )
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

unwritableReport :: Assertion
unwritableReport = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign ((layoutWorld values){worldUnwritable = Set.singleton "/work/report.json"}) arguments
    outcome @?= stopped (UnwritableFile "/work/report.json")
    length [() | RanSuite{} <- worldLog world] @?= 5

{- | Two report targets, of which the first, the second, or both can't take the report.
The program writes to every target in the order of the command line, also after a write that failed.
The failure names the first target that failed, and each writable target holds the report's bytes.
-}
everyReportTarget :: Assertion
everyReportTarget = do
    values <- either assertFailure pure fixture
    let targets = ["/work/report.json", "/work/other.json"] :: [FilePath]
        report = RegularFile (expectedReport values)
        cases =
            [ (["/work/report.json"], UnwritableFile "/work/report.json")
            , (["/work/other.json"], UnwritableFile "/work/other.json")
            , (targets, UnwritableFile "/work/report.json")
            ]
    results <- traverse (\(unwritable, _) -> campaign ((layoutWorld values){worldUnwritable = Set.fromList unwritable}) (reportingTo targets)) cases
    [(outcome, [(path, worked) | Wrote path _ worked <- reverse (worldLog world), path `elem` targets], [Map.lookup target (worldEntries world) == Just report | target <- targets]) | (outcome, world) <- results]
        @?= [ (stopped failure, [(target, target `notElem` unwritable) | target <- targets], [target `notElem` unwritable | target <- targets])
            | (unwritable, failure) <- cases
            ]

{- | Two report targets that are one path after the join with the root give one write.
Two paths of one file through a symbolic link stay two writes of the same bytes.
-}
samePathTargets :: Assertion
samePathTargets = do
    values <- either assertFailure pure fixture
    let report = expectedReport values
        linked = "/work/linked/report.json" :: FilePath
    (_, joined) <- campaign (layoutWorld values) (reportingTo ["report.json", root </> "report.json"])
    [path | Wrote path _ _ <- worldLog joined, path == root </> "report.json"] @?= [root </> "report.json"]
    (_, twice) <- campaign (withEntry "/work/linked" (Just (SymbolicLink "/work")) (layoutWorld values)) (reportingTo ["/work/report.json", linked])
    [(path, bytes) | Wrote path bytes _ <- reverse (worldLog twice), path `elem` ["/work/report.json", linked]] @?= [("/work/report.json", report), (linked, report)]

-- | The default command line with these report targets in place of its own.
reportingTo :: [FilePath] -> [String]
reportingTo targets = take 5 arguments <> concat [["--report", "json=" <> target] | target <- targets]

-- | A report path that names an existing directory, which the write leaves unchanged.
reportOntoDirectory :: Assertion
reportOntoDirectory = do
    values <- either assertFailure pure fixture
    (outcome, world) <- campaign (withEntry "/work/report.json" (Just Directory) (layoutWorld values)) arguments
    (outcome, Map.lookup "/work/report.json" (worldEntries world)) @?= (stopped (UnwritableFile "/work/report.json"), Just Directory)

{- | A root whose package description is a symbolic link to a file elsewhere, beside a directory named like a package description.
The request for the root's regular files follows the link, as cabal does, and never lists the directory.
-}
rootEntries :: Assertion
rootEntries = do
    values <- either assertFailure pure fixture
    let world =
            withEntry (root </> "old.cabal") (Just Directory)
                . withEntry (root </> "layout.cabal") (Just (SymbolicLink "/work/shared/layout.cabal"))
                . withEntry "/work/shared/layout.cabal" (Just (RegularFile (descriptionWith ["layout-test"])))
                . withEntry "/work/shared" (Just Directory)
                $ layoutWorld values
    (outcome, _) <- campaign world arguments
    snd (outcomeExit outcome) @?= UndetectedMutants

{- | A world that already holds the directory of the run that its random bytes give.
The run's directory must be new, which makes everything below it new by construction.
-}
existingRunDirectory :: Assertion
existingRunDirectory = do
    values <- either assertFailure pure fixture
    let runs = runsDirectory root
        world = foldr (\path -> withEntry path (Just Directory)) (layoutWorld values) [root </> "dist-infector", root </> "dist-infector/infector", runs, runDirectoryOf values]
    (outcome, after) <- campaign world arguments
    (outcome, ranCabal after) @?= (stopped (RunDirectoryExists (runDirectoryOf values)), False)

{- | A mutable source, a capture, a failure marker, and the plan whose bytes the interpreter can't read, and a mutable source whose link leads to such a file.
Each gives the unreadable-file failure with its path, so a file that vanished never looks like a module that the plugin skipped.
A directory with a capture's name is one such capture.
The marker's path ends in @.failure@, which marks the file as a failure marker, and the linked source's path is its canonical path.
-}
unreadableFiles :: Assertion
unreadableFiles = do
    values <- either assertFailure pure fixture
    let captures = runDirectoryOf values </> "captures"
        strayCapture = captureName "/work/elsewhere/suite" <> ".json"
        strayMarker = captureName "/work/elsewhere/suite" <> ".failure"
        linkedSource = "/work/elsewhere/Other.hs" :: FilePath
    rootPath <- maybe (assertFailure "expected an absolute root") pure (parseAbsolutePath (Text.pack root))
    sourcePaths <- traverse (maybe (assertFailure "expected an absolute source") pure . parseAbsolutePath . Text.pack) [root </> "src/Layout.hs", linkedSource]
    -- Cabal starts with the session of the linked source's canonical path, which the program reads only after the build.
    linkedSession <- either (assertFailure . show) (pure . encodeSession) (session rootPath (Set.fromList sourcePaths))
    let cases =
            [ (withEntry (root </> "src/Other.hs") (Just Unreadable), UnreadableFile (root </> "src/Other.hs"))
            , (withCabal (\cabal -> cabal{cabalCaptureExtras = [(strayCapture, Directory)]}), UnreadableFile (captures </> strayCapture))
            , (withCabal (\cabal -> cabal{cabalCaptureExtras = [(strayMarker, Unreadable)]}), UnreadableFile (captures </> strayMarker))
            , (withOutput "cache/plan.json" (Just Unreadable), UnreadableFile (root </> "dist-infector/cache/plan.json"))
            , (withCabal (\cabal -> cabal{cabalSession = linkedSession}) . withEntry (root </> "src/Other.hs") (Just (SymbolicLink linkedSource)) . withEntry linkedSource (Just Unreadable), UnreadableFile linkedSource)
            ]
    results <- traverse (\(change, _) -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= [stopped failure | (_, failure) <- cases]

-- | The only manifest of @src/Other.hs@ is a file that the interpreter can't read, so the file lacks a current manifest, and that manifest is the hint.
unreadableManifest :: Assertion
unreadableManifest = do
    values <- either assertFailure pure fixture
    (outcome, _) <- campaign (withOutput "build/layout-0/build/Other.infector.json" (Just Unreadable) (layoutWorld values)) arguments
    outcome @?= stopped (MissingManifests ((fixtureOther values, []) :| []) [root </> "dist-infector/build/layout-0/build/Other.infector.json"])

-- | The manifest of @src/Other.hs@ below the build directory is a symbolic link to a current manifest elsewhere, which the walk below the build directory never follows.
linkedManifest :: Assertion
linkedManifest = do
    values <- either assertFailure pure fixture
    let elsewhere = "/work/elsewhere/Other.infector.json" :: FilePath
        world =
            withOutput "build/layout-0/build/Other.infector.json" (Just (SymbolicLink elsewhere))
                . withEntry elsewhere (Just (RegularFile (encodeManifest (manifestOf values (fixtureOther values) "Other" otherSource []))))
                . withEntry "/work/elsewhere" (Just Directory)
                $ layoutWorld values
    (outcome, _) <- campaign world arguments
    outcome @?= stopped (MissingManifests ((fixtureOther values, []) :| []) [])

{- | A suite whose working directory doesn't exist, and a baseline whose standard output the interpreter can't create.
Each run is one that didn't start, which ends the campaign with the status 5, the suite, and its executable.
-}
failuresBeforeTheProcess :: Assertion
failuresBeforeTheProcess = do
    values <- either assertFailure pure fixture
    (_, full) <- campaign (layoutWorld values) arguments
    baselineOutput <- case [standardOutput | RanSuite _ standardOutput _ <- reverse (worldLog full)] of
        output : _ -> pure output
        [] -> assertFailure "expected a baseline run"
    let cases =
            [ withCabal (\cabal -> cabal{cabalSuites = [(executable, options, root </> "gone") | (executable, options, _) <- cabalSuites cabal]})
            , \world -> world{worldUnwritable = Set.singleton baselineOutput}
            ]
    results <- traverse (\change -> campaign (change (layoutWorld values)) arguments) cases
    -- Cabal spells the executable from the package's directory, so the missing package directory leaves the plain spelling.
    map fst results @?= [stopped (SuiteDidNotStart suiteId executable) | executable <- [cabalSpelling (root </> "gone") suiteExecutable, cabalSpelling root suiteExecutable]]

-- | A baseline that didn't start, and a run of the survived mutant that didn't start.
suitesThatDidNotStart :: Assertion
suitesThatDidNotStart = do
    values <- either assertFailure pure fixture
    (_, survived, _, _) <- mutantIds values
    let notStarted = [(active, if active == Just (digits survived) then SuiteAct [] Nothing else act) | (active, act) <- actsOf values]
        cases = [withActs suiteExecutable [(Nothing, SuiteAct [] Nothing)], withActs suiteExecutable notStarted]
    results <- traverse (\change -> campaign (change (layoutWorld values)) arguments) cases
    map fst results @?= replicate 2 (stopped (SuiteDidNotStart suiteId (cabalSpelling root suiteExecutable)))

-- | A @.gitignore@ and a session file that the interpreter can't write, each named in its failure before cabal starts.
unwritableWorkspace :: Assertion
unwritableWorkspace = do
    values <- either assertFailure pure fixture
    let paths = [root </> "dist-infector/.gitignore", sessionFile values]
    results <- traverse (\path -> campaign ((layoutWorld values){worldUnwritable = Set.singleton path}) arguments) paths
    [(outcome, ranCabal world) | (outcome, world) <- results] @?= [(stopped (UnwritableFile path), False) | path <- paths]

{- | A package whose one library is the internal library @helper@, which makes the campaign build the suites before it captures them.
The wrapper flag belongs to each unit's configuration, so the build run carries the test run's flag, and cabal configures each unit once.
The campaign completes with the report of the default project.
-}
internalLibraryRuns :: Assertion
internalLibraryRuns = do
    values <- either assertFailure pure fixture
    let description =
            encodeUtf8 . Text.unlines $
                [ "cabal-version: 3.0"
                , "name: layout"
                , "version: 0"
                , "library helper"
                , "  exposed-modules: Layout Other"
                , "  hs-source-dirs: src"
                , "  build-depends: base"
                , "  default-language: Haskell2010"
                , "test-suite layout-test"
                , "  type: exitcode-stdio-1.0"
                , "  main-is: Main.hs"
                , "  hs-source-dirs: test"
                , "  build-depends: base, helper"
                , "  default-language: Haskell2010"
                ]
        (beforeLibrary, fromLibrary) = ByteString.breakSubstring "\"lib\"" (planWith [("layout-test", suiteExecutable)])
        plan = beforeLibrary <> "\"lib:helper\"" <> ByteString.drop 5 fromLibrary
        world =
            withOutput "cache/plan.json" (Just (RegularFile plan))
                . withEntry (root </> "layout.cabal") (Just (RegularFile description))
                $ layoutWorld values
        wrapper :: String
        wrapper = "--test-wrapper=/work/bin/infector"
    (outcome, after) <- campaign world arguments
    snd (outcomeExit outcome) @?= UndetectedMutants
    Map.lookup "/work/report.json" (worldEntries after) @?= Just (RegularFile (expectedReport values))
    [take 2 run <> filter ("--test-wrapper=" `isPrefixOf`) run | RanCabal run _ _ <- reverse (worldLog after)]
        @?= [["test", "all:tests"], ["build", "all:tests", wrapper], ["test", "all", wrapper]]

{- | A plan that doesn't decode, a mutable source whose canonical path holds a carriage return, and an environment of infector's names alone.
The plan fails after the build, and the session and the environment fail before cabal starts.
-}
protocolFailures :: Assertion
protocolFailures = do
    values <- either assertFailure pure fixture
    let linked = root </> "src/Ot\rher.hs"
        plan = root </> "dist-infector/cache/plan.json"
    unrepresentable <- maybe (assertFailure "expected an absolute path") pure (parseAbsolutePath (Text.pack linked))
    decodeFailure <- either pure (const (assertFailure "expected a plan that doesn't decode")) (decodeBuildPlan "{")
    let world = layoutWorld values
        cases =
            [ (withOutput "cache/plan.json" (Just (RegularFile "{")) world, UndecodablePlan plan decodeFailure, False)
            , (withEntry (root </> "src/Other.hs") (Just (SymbolicLink linked)) (withEntry linked (Just (RegularFile otherSource)) world), RefusedSession (UnrepresentablePath unrepresentable), True)
            , (world{worldEnvironment = [("INFECTOR_ACTIVE", "0000000000000000")]}, EnvironmentWithoutVariables, True)
            ]
    results <- traverse (\(changed, _, _) -> campaign changed arguments) cases
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped failure, unchanged) | (_, failure, unchanged) <- cases]

{- | A root whose canonical path holds a lone surrogate, and a mutable file whose symbolic link leads to such a path.
Each fails with the path as given, and nothing converts the path lossily.
-}
pathsNotUnicode :: Assertion
pathsNotUnicode = do
    values <- either assertFailure pure fixture
    let strangeRoot = "/work/lay\xDCFFout" :: FilePath
        strangeSource = root </> "src/Ot\xDC80her.hs"
        world = layoutWorld values
        cases =
            [ (relocated strangeRoot world, PathNotUnicode strangeRoot)
            , (withEntry (root </> "src/Other.hs") (Just (SymbolicLink strangeSource)) (withEntry strangeSource (Just (RegularFile otherSource)) world), PathNotUnicode strangeSource)
            ]
    results <- traverse (\(changed, _) -> campaign changed arguments) cases
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped failure, True) | (_, failure) <- cases]

-- | The world with its project below another root, which every entry below the old root follows.
relocated :: FilePath -> World -> World
relocated newRoot world = world{worldRoot = newRoot, worldEntries = Map.mapKeys moved (worldEntries world)}
  where
    moved :: FilePath -> FilePath
    moved path
        | root `isPrefixOf` path = newRoot <> drop (length root) path
        | otherwise = path

{- | A root whose canonical path is relative, and a mutable file whose symbolic link leads to a relative path.
Each fails with the path as given before any change, and nothing makes the path absolute on its own.
-}
pathsNotAbsolute :: Assertion
pathsNotAbsolute = do
    values <- either assertFailure pure fixture
    let relativeRoot = "work/layout" :: FilePath
        relativeSource = "work/elsewhere/Other.hs" :: FilePath
        world = layoutWorld values
        cases =
            [ (relocated relativeRoot world, PathNotAbsolute relativeRoot)
            , (withEntry (root </> "src/Other.hs") (Just (SymbolicLink relativeSource)) (withEntry relativeSource (Just (RegularFile otherSource)) world), PathNotAbsolute relativeSource)
            ]
    results <- traverse (\(changed, _) -> campaign changed arguments) cases
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped failure, True) | (_, failure) <- cases]

-- | The default campaign asks for exactly 16 random bytes, and a system that answers 8 or 17 fails the campaign with that count before any change.
randomBytes :: Assertion
randomBytes = do
    values <- either assertFailure pure fixture
    (_, full) <- campaign (layoutWorld values) arguments
    [count | DrewRandom count <- worldLog full] @?= [16]
    results <- traverse (\count -> campaign ((layoutWorld values){worldRandom = [ByteString.pack [1 .. fromIntegral count]]}) arguments) counts
    [(outcome, changedNothing after) | (outcome, after) <- results] @?= [(stopped (UnusableRandomBytes count), True) | count <- counts]
  where
    counts :: [Int]
    counts = [8, 17]
