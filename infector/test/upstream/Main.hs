{-# LANGUAGE OverloadedStrings #-}

-- | Run the built command on pinned public source trees.
module Main (main) where

import Control.Exception (bracket, bracket_, mask, onException)
import Control.Monad (forM_, unless, void, when)
import Data.ByteString qualified as Bytes
import Data.Kind (Type)
import Data.List (elemIndex, intercalate, isInfixOf, isPrefixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import FixtureGit (isolateFixtureRepositories)
import GHC.Clock (getMonotonicTimeNSec)
import Infector.Core.BuildPlan (BuildPlan (planUnits), ComponentName (LibraryComponent), PlanComponent (componentName), PlanUnit (unitComponents, unitDistDir, unitPackageName), decodeBuildPlan, localTestSuites)
import Infector.Core.ManifestFile (decodeManifest)
import Infector.Core.Workspace (BaselineOutputPaths (baselineOutputStandardOutput), baselineOutputPaths, planPath, runsDirectory)
import Infector.Protocol.Manifest (Instrumentation (instrumentationMutants), Manifest (manifestOutcome, manifestSource), ModuleOutcome (Instrumented), SourceFile (sourceFilePath), mutantRecordId)
import Infector.Protocol.MutantIdentity qualified as Protocol
import Infector.Protocol.SourceText (patchLine, patchSpan, sourceText)
import NativeReport (Mutant (mutantId, mutantOriginal, mutantReplacement, mutantRuns, mutantSpan, mutantStatus), MutantStatus (Duplicate, Equivalent, Ignored, Killed, NotActivated, NotReached, OutputLimit, Survived, Timeout), Report (reportFiles, reportSuites), ReportedFile (reportedMutants, reportedPath), SourceSpan (SourceSpan, spanEndColumn, spanEndLine, spanStartColumn, spanStartLine), SuiteRecord (suiteId), readReport)
import System.Directory (canonicalizePath, copyFile, createDirectory, doesDirectoryExist, getCurrentDirectory, listDirectory, removeDirectoryRecursive, removeFile)
import System.Environment (getArgs, lookupEnv, setEnv, unsetEnv)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeBaseName, takeDirectory, takeFileName, (</>))
import System.IO (BufferMode (LineBuffering), hPutStrLn, hSetBuffering, stderr, stdout)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)
import Text.Printf (printf)

main :: IO ()
main = do
    isolateFixtureRepositories
    hSetBuffering stdout LineBuffering
    root <- getCurrentDirectory
    arguments <- getArgs
    infector <- case arguments of
        [binary] -> canonicalizePath binary
        _ -> fail "expected the path to the built infector executable"
    temporary <- getCanonicalTemporaryDirectory
    mask $ \restore -> do
        scratch <- createTempDirectory temporary "infector-upstream"
        let check = do
                parsec <- checkout scratch "parsec" "6845fdd1cad92717f6a03cf3975b16c3ec7727cd"
                checkParsec root infector parsec
                containers <- checkout scratch "containers" "953428ad079d5708df696442f9bdeaccd1acfc6c"
                checkContainers root infector containers
        restore (withTestSetting "TASTY_QUICKCHECK_REPLAY" "42" check)
            `onException` hPutStrLn stderr ("Retained upstream test output in " <> scratch)
        removeDirectoryRecursive scratch

checkout :: FilePath -> String -> String -> IO FilePath
checkout scratch name revision = do
    let project = scratch </> name
        repository = "https://github.com/haskell/" <> name <> ".git"
        git arguments = void (run project "git" arguments ExitSuccess)
    createDirectory project
    putStrLn ("Fetching haskell/" <> name <> " at " <> revision)
    git ["init", "--quiet"]
    git ["fetch", "--quiet", "--depth=1", repository, revision]
    git ["checkout", "--quiet", "--detach", "FETCH_HEAD"]
    writeFile (project </> "cabal.project.local") "index-state: 2026-11-30T10:13:29Z\njobs: 2\n"
    pure project

checkParsec :: FilePath -> FilePath -> FilePath -> IO ()
checkParsec root infector project = do
    let parsecTests, control, character, number :: Text
        parsecTests = "parsec:test:parsec-tests"
        control = "9a3c62599530446c"
        character = "0af8b3a0b1adbef2"
        number = "98f8c20725cac426"
    checkPlainSuites project 4
    let passingBug = "Quality of output of Text.Parsec.Token.float (#35): OK" :: String
    (survivor, terminal, originalReport) <- replay project infector [] token control 438 70 ">" ">=" Survived (Just parsecTests)
    contains terminal "('\\026' > '\\026', '\\026' >= '\\026')"
    compareBaseline project originalReport parsecTests [passingBug]
    comparePatch project token control terminal parsecTests ExitSuccess [passingBug]
    (unreached, _, _) <- replay project infector [] token character 422 71 ">" ">=" NotReached Nothing
    (_, numeric, _) <- replay project infector [] token number 584 45 "+" "-" Killed (Just parsecTests)
    let bug :: [String]
        bug = ["Quality of output of Text.Parsec.Token.float (#35):", "expected: Right 1.5339794352098402e-118", "unexpected end of input"]
    activeOutput numeric >>= \output -> mapM_ (contains output) bug
    comparePatch project token number numeric parsecTests (ExitFailure 1) bug
    checkEquality parsecTests passingBug
    checkLanguageCase parsecTests passingBug
    checkBoundary "infector-string-boundary" "StringBoundary.hs" "quoted" survivor
    checkBoundary "infector-character-boundary" "CharacterBoundary.hs" "character" unreached
    checkTabColumns parsecTests passingBug
    withDisabledRules project $ withSuite "infector-numeric-escape" "NumericEscape.hs" (checkNumericEscape project infector token)
  where
    token :: FilePath
    token = "src/Text/Parsec/Token.hs"

    publicSuites :: [String]
    publicSuites = ["parsec-tests", "parsec-issue127", "parsec-issue171", "parsec-issue175"]

    passedPublic :: [String]
    passedPublic = ["Test suite " <> name <> ": PASS" | name <- publicSuites]

    withSuite :: String -> FilePath -> (Text -> IO ()) -> IO ()
    withSuite name file = withFixtureSuite (project </> "parsec.cabal") "test" (root </> "infector/fixtures/upstream/parsec" </> file) name []

    checkEquality :: Text -> String -> IO ()
    checkEquality public passing = do
        let path :: FilePath
            path = "src/Text/Parsec/Error.hs"
            edits :: [(Text, Int, Text, Text, String)]
            edits =
                [ ("9c4242eb3f987805", 22, "==", "/=", "[False,False,True,False]")
                , ("1c1c3c6d89fc01e7", 36, "&&", "||", "[True,True,True,False]")
                , ("8cb7ef2505a2c3aa", 53, "==", "/=", "[False,True,False,False]")
                ]
            outcomes :: String -> String
            outcomes values = "error equality: " <> values
            equality identifier = replay project infector [] path identifier 170
        forM_ edits $ \(identifier, column, original, replacement, _) -> do
            (_, output, report) <- equality identifier column original replacement NotReached Nothing
            compareBaseline project report public [passing]
            comparePatch project path identifier output "all" ExitSuccess passedPublic
        withSuite "infector-error-equality" "ErrorEquality.hs" $ \suite ->
            forM_ edits $ \(identifier, column, original, replacement, values) -> do
                (_, output, report) <- equality identifier column original replacement Killed (Just suite)
                compareBaseline project report suite [outcomes "[True,False,False,False]"]
                activeOutput output >>= (`contains` outcomes values)
                comparePatch project path identifier output suite (ExitFailure 1) [outcomes values]

    checkLanguageCase :: Text -> String -> IO ()
    checkLanguageCase public passing = do
        let path :: FilePath
            path = "src/Text/Parsec/Language.hs"
            edits :: [(Text, Int, Int, Text, Text, String)]
            edits =
                [ ("08849344d88d0305", 68, 36, "False", "True", "([True,False,False],[True,False,False])")
                , ("f5101a1b8246d83e", 92, 35, "True", "False", "([True,True,False],[True,True,False])")
                ]
            observations :: String -> String
            observations values = "reserved word case: " <> values
        forM_ edits $ \(identifier, line, column, original, replacement, _) -> do
            (_, output, report) <- replay project infector [] path identifier line column original replacement NotReached Nothing
            compareBaseline project report public [passing]
            comparePatch project path identifier output "all" ExitSuccess passedPublic
        withSuite "infector-reserved-case" "LanguageCase.hs" $ \suite ->
            forM_ edits $ \(identifier, line, column, original, replacement, values) -> do
                (_, output, report) <- replay project infector [] path identifier line column original replacement Killed (Just suite)
                compareBaseline project report suite [observations "([True,False,False],[True,True,False])"]
                activeOutput output >>= (`contains` observations values)
                comparePatch project path identifier output suite (ExitFailure 1) [observations values]

    checkBoundary :: String -> FilePath -> String -> Mutant -> IO ()
    checkBoundary name file label before = withSuite name file $ \suite -> do
        let message verdict = verdict <> " " <> label <> " U+001A"
            site = mutantSpan before
            identifier = mutantId before
        (_, terminal, report) <- replay project infector [] token identifier (spanStartLine site) (spanStartColumn site) (mutantOriginal before) (mutantReplacement before) Killed (Just suite)
        compareBaseline project report suite [message "rejected"]
        activeOutput terminal >>= (`contains` message "accepted")
        comparePatch project token identifier terminal suite (ExitFailure 1) [message "accepted"]

    checkTabColumns :: Text -> String -> IO ()
    checkTabColumns public passing = do
        let path :: FilePath
            path = "src/Text/Parsec/Pos.hs"
            identifier :: Text
            identifier = "5aae69bc199c75b6"
            tab = replay project infector [] path identifier 119 63 "`mod`" "`div`"
            wrong :: String
            wrong = "tab columns: [9,10,16,16]"
        (_, before, baseline@(RunReport _ report)) <- tab NotReached Nothing
        let suites = sort (map suiteId (reportSuites report))
        unless (suites == sort ["parsec:test:" <> Text.pack name | name <- publicSuites]) (fail ("expected the four public Parsec suites, found " <> show suites))
        compareBaseline project baseline public [passing]
        comparePatch project path identifier before "all" ExitSuccess passedPublic
        withSuite "infector-tab-columns" "TabColumns.hs" $ \suite -> do
            (_, after, extended) <- tab Killed (Just suite)
            compareBaseline project extended suite ["tab columns: [9,9,17,17]"]
            activeOutput after >>= (`contains` wrong)
            comparePatch project path identifier after suite (ExitFailure 1) [wrong]

checkContainers :: FilePath -> FilePath -> FilePath -> IO ()
checkContainers root infector project = do
    let path :: FilePath
        path = "containers/src/Data/Set/Internal.hs"
        identifier, suite :: Text
        identifier = "e5d9e7a1ce0d0fb8"
        suite = "containers-tests:test:set-properties"
        rank :: [String]
        rank = ["lookupIndex:", "expected: 1", "but got: -1"]
        checkCache stage = do
            putStrLn ("Checking the " <> stage <> " instrumented build")
            (_, output, result@(RunReport _ report)) <- replay project infector ["--mutate-package", "containers"] path identifier 1523 25 "+" "-" Killed (Just suite)
            unless (length (reportSuites report) == 15 && all (isPrefixOf "containers/src/" . reportedPath) (reportFiles report)) (fail "unexpected suite or package scope")
            checkLibraryManifests project "Data/Set/Internal" identifier
            compareBaseline project result suite ["lookupIndex: OK", "All 124 tests passed"]
            activeOutput output >>= \actual -> mapM_ (contains actual) rank
            pure output
    checkPlainSuites project 15
    exists <- doesDirectoryExist (project </> "dist-infector")
    when exists (fail "the first instrumented build must start in a fresh directory")
    _ <- checkCache "first"
    warm <- checkCache "cached"
    comparePatch project path identifier warm suite (ExitFailure 1) rank
    let properSubset, intSetSuite :: Text
        properSubset = "c00e12371d7dc3e6"
        intSetSuite = "containers-tests:test:intset-properties"
        witnesses :: [String]
        witnesses = ["prop_isProperSubsetOf: FAIL", "fromList [] fromList []"]
    (_, output, report) <- replay project infector ["--mutate-package", "containers"] path properSubset 690 25 "&&" "||" Killed (Just intSetSuite)
    checkLibraryManifests project "Data/Set/Internal" properSubset
    compareBaseline project report intSetSuite ["prop_isProperSubsetOf: OK", "All 102 tests passed"]
    activeOutput output >>= \actual -> mapM_ (containsWords actual) witnesses
    comparePatch project path properSubset output intSetSuite (ExitFailure 1) witnesses
    partial <- run project infector ["run", "--mutate-package", "containers", "--mutant", "12c421c830a635d6"] (ExitFailure 64)
    contains partial "mutant 12c421c830a635d6 was rejected: partial-occurrence (not instrumented in containers-tests-0-inplace)"
    checkSequenceSplits infector project
    checkTreeLevels root infector project
    checkBitQueueDisplay root infector project
    checkBiconnectedComponents root infector project
    checkGraphIndegree root infector project
    checkGraphKeyComparisons root infector project
    withDisabledRules project $ do
        let file = project </> "guard-report.json"
        (_, directory) <- campaign project infector ["--mutate-package", "containers", "--mutant", "2ae77f6d9eda17cb", "--report", "json=" <> file] ExitSuccess
        guardReport <- readReport file >>= either fail pure
        bytes <- Bytes.readFile file
        let actual = [(mutantId m, mutantStatus m, mutantRuns m) | f <- reportFiles guardReport, m <- reportedMutants f]
        unless (length (reportSuites guardReport) == 15 && actual == [("2ae77f6d9eda17cb", Equivalent, Map.empty)] && "\"baseline\": \"not-run\"" `Bytes.isInfixOf` bytes) (fail "the ordered mergeTips guards started a test")
        phases <- listDirectory directory
        when (any (`elem` phases) ["baseline", "repeat", "mutants"]) (fail "unexpected suite output for the proven guard")
        checkLibraryManifests project "Data/IntMap/Internal" "2ae77f6d9eda17cb"

withDisabledRules :: FilePath -> IO a -> IO a
withDisabledRules project action = bracket (Bytes.readFile config) (Bytes.writeFile config) $ \_ -> do
    appendFile config "package *\n  ghc-options: -fno-enable-rewrite-rules\n"
    action
  where
    config = project </> "cabal.project.local"

-- | Change only the numeric guard's trailing whitespace so Git selects its original tokens.
checkNumericEscape :: FilePath -> FilePath -> FilePath -> Text -> IO ()
checkNumericEscape project infector token suite = do
    let target = project </> token
        file = project </> "escape-report.json"
    original <- Bytes.readFile target
    let mark line = if "if code > 0x10FFFF" `Bytes.isInfixOf` line then line <> " " else line
        marked = Bytes.intercalate "\n" (map mark (Bytes.split 10 original))
    when (marked == original) (fail "numeric escape guard missing")
    _ <-
        bracket_ (Bytes.writeFile target marked) (Bytes.writeFile target original) $
            run project infector ["run", "--mutate-package", "parsec", "--since", "HEAD", "--group-duplicates", "--report", "json=" <> file] (ExitFailure 1)
    report <- readReport file >>= either fail pure
    let edits = [(mutantId m, (mutantStatus m, mutantRuns m)) | f <- reportFiles report, m <- reportedMutants f]
        expected :: [(Text, (MutantStatus, Map.Map Text MutantStatus))]
        expected = [("203a9cc01d48f4c6", (Killed, Map.singleton suite Killed)), ("361f6af77df65094", (Survived, Map.singleton suite Survived)), ("cbffc29232b1520d", (Duplicate, Map.empty))]
    bytes <- Bytes.readFile file
    unless (sort edits == expected && "\"duplicate-of\": \"203a9cc01d48f4c6\"" `Bytes.isInfixOf` bytes) (fail "the numeric escape mutations lost their representative or suite attribution")

checkSequenceSplits :: FilePath -> FilePath -> IO ()
checkSequenceSplits infector project = do
    let path :: FilePath
        path = "containers/src/Data/Sequence/Internal.hs"
        suite :: Text
        suite = "containers-tests:test:seq-properties"
        check :: Text -> Int -> Int -> String -> [String] -> IO ()
        check identifier line column name witness = do
            (_, output, report) <- replay project infector ["--mutate-package", "containers"] path identifier line column "-" "+" Killed (Just suite)
            checkLibraryManifests project "Data/Sequence/Internal" identifier
            compareBaseline project report suite [name <> ": OK", "All 174 tests passed"]
            let failure = (name <> ": FAIL") : witness
            activeOutput output >>= \actual -> mapM_ (containsWords actual) failure
            comparePatch project path identifier output suite (ExitFailure 1) failure
    check "d361c8b7cdfaabf2" 4032 37 "chunksOf" ["Single (Elem {getElem = 2}) 2 EmptyT /= Single (Elem {getElem = 2})"]
    check "acaa852ddd1fcc3f" 3827 52 "splitAt" ["([3],[5]) /= ([3,5],[])"]

checkTreeLevels :: FilePath -> FilePath -> FilePath -> IO ()
checkTreeLevels root infector project = do
    let path :: FilePath
        path = "containers/src/Data/Tree.hs"
        identifier, public :: Text
        identifier = "e36e5d1645d2d0a1"
        public = "containers-tests:test:tree-properties"
        levels = replay project infector ["--mutate-package", "containers"] path identifier 417 9 "takeWhile" "dropWhile"
        emptyLevels :: String
        emptyLevels = "tree levels: [[],[],[],[]]"
    (_, timedOut, report) <- levels Timeout (Just public)
    contains timedOut ("Timed out in: " <> Text.unpack public)
    checkLibraryManifests project "Data/Tree" identifier
    compareBaseline project report public ["unfoldTreeM_BF: OK", "unfoldForestM_BF: OK"]
    withTestSetting "TASTY_PATTERN" "unfoldTreeM_BF"
        $ withTestSetting "TASTY_TIMEOUT" "2s"
        $ comparePatch project path identifier timedOut public (ExitFailure 1) ["unfoldTreeM_BF: TIMEOUT", "Timed out after 2s"]
    withContainersSuite root project "infector-tree-levels" "TreeLevels.hs" [] $ \suite -> do
        (_, output, extended) <- levels Killed (Just suite)
        compareBaseline project extended suite ["tree levels: [[1],[2,3],[4]]"]
        activeOutput output >>= (`contains` emptyLevels)
        comparePatch project path identifier output suite (ExitFailure 1) [emptyLevels]

checkBitQueueDisplay :: FilePath -> FilePath -> FilePath -> IO ()
checkBitQueueDisplay root infector project = do
    let path :: FilePath
        path = "containers/src/Utils/Containers/Internal/BitQueue.hs"
        identifier, public :: Text
        identifier = "1d4ccec3b765d736"
        public = "containers-tests:test:bitqueue-properties"
        runDisplay = replay project infector ["--mutate-package", "containers"] path identifier 58 54 "-" "+"
        sizes :: [String]
        sizes = ["Size 0: OK", "Size 1: OK"]
        missingWord :: String
        missingWord = "bit queue display: ((1,0),[])"
    (_, publicOutput, publicReport) <- runDisplay NotReached Nothing
    checkLibraryManifests project "Utils/Containers/Internal/BitQueue" identifier
    compareBaseline project publicReport public sizes
    comparePatch project path identifier publicOutput public ExitSuccess sizes
    withContainersSuite root project "infector-bit-queue-display" "BitQueueDisplay.hs" [] $ \suite -> do
        (_, output, report) <- runDisplay Killed (Just suite)
        compareBaseline project report suite ["bit queue display: ((2,0),[0])"]
        activeOutput output >>= (`contains` missingWord)
        comparePatch project path identifier output suite (ExitFailure 1) [missingWord]

checkBiconnectedComponents :: FilePath -> FilePath -> FilePath -> IO ()
checkBiconnectedComponents root infector project = do
    let path :: FilePath
        path = "containers/src/Data/Graph.hs"
        identifier, public :: Text
        identifier = "702af28e0fcdce24"
        public = "containers-tests:test:graph-properties"
        components = replay project infector ["--mutate-package", "containers"] path identifier 818 27 "min" "max" Killed
        counterexample :: [String]
        counterexample = ["prop_bcc: FAIL", "UndirectedG (array (-1,2) [(-1,[2,1,0,0,0]),(0,[2,-1,-1,-1]),(1,[-1]),(2,[-1,0])])"]
        splitTriangle :: String
        splitTriangle = "biconnected components: [[1,3],[2,3]]"
    (_, output, report) <- components (Just public)
    checkLibraryManifests project "Data/Graph" identifier
    compareBaseline project report public ["prop_bcc: OK", "All 10 tests passed"]
    activeOutput output >>= \actual -> mapM_ (containsWords actual) counterexample
    comparePatch project path identifier output public (ExitFailure 1) counterexample
    withContainersSuite root project "biconnected-triangle" "BiconnectedTriangle.hs" [] $ \suite -> do
        (_, triangle, extended) <- components (Just suite)
        compareBaseline project extended suite ["biconnected components: [[1,2,3]]"]
        activeOutput triangle >>= (`contains` splitTriangle)
        comparePatch project path identifier triangle suite (ExitFailure 1) [splitTriangle]

checkGraphIndegree :: FilePath -> FilePath -> FilePath -> IO ()
checkGraphIndegree root infector project = do
    let path :: FilePath
        path = "containers/src/Data/Graph.hs"
        identifier, public :: Text
        identifier = "26ee2fcdf952ff6d"
        options, graphTests :: [String]
        options = ["--mutate-package", "containers"]
        public = "containers-tests:test:graph-properties"
        graphTests = ["buildG: OK", "All 10 tests passed"]
        counts :: String -> String
        counts values = "incoming edges: " <> values
    (_, publicOutput, report) <- replay project infector options path identifier 451 25 "(+)" "(-)" NotReached Nothing
    checkLibraryManifests project "Data/Graph" identifier
    compareBaseline project report public graphTests
    comparePatch project path identifier publicOutput public ExitSuccess graphTests
    withContainersSuite root project "infector-graph-indegree" "GraphIndegree.hs" ["array"] $ \suite -> do
        (_, output, extended) <- replay project infector options path identifier 451 25 "(+)" "(-)" Killed (Just suite)
        compareBaseline project extended suite [counts "[0,2,1,0]"]
        activeOutput output >>= (`contains` counts "[0,-2,-1,0]")
        comparePatch project path identifier output suite (ExitFailure 1) [counts "[0,-2,-1,0]"]

checkGraphKeyComparisons :: FilePath -> FilePath -> FilePath -> IO ()
checkGraphKeyComparisons root infector project = do
    let path :: FilePath
        path = "containers/src/Data/Graph.hs"
        identifier, public :: Text
        identifier = "42e88709453bf3ac"
        public = "containers-tests:test:graph-properties"
        search = replay project infector ["--mutate-package", "containers"] path identifier 558 51 "`div`" "`mod`"
        graphTests, slowLookup :: [String]
        graphTests = ["graphFromEdges: OK", "All 10 tests passed"]
        slowLookup = ["Just 1022", "key comparisons: 512"]
    (_, original, publicReport) <- search Survived (Just public)
    checkLibraryManifests project "Data/Graph" identifier
    compareBaseline project publicReport public graphTests
    comparePatch project path identifier original public ExitSuccess graphTests
    withContainersSuite root project "infector-graph-key-comparisons" "GraphKeyComparisons.hs" ["process"] $ \suite -> do
        (_, changed, extended) <- search Killed (Just suite)
        compareBaseline project extended suite ["Just 1022", "key comparisons: 10"]
        activeOutput changed >>= \output -> mapM_ (contains output) slowLookup
        comparePatch project path identifier changed suite (ExitFailure 1) slowLookup

withContainersSuite :: FilePath -> FilePath -> String -> FilePath -> [String] -> (Text -> IO ()) -> IO ()
withContainersSuite root project name file =
    withFixtureSuite (project </> "containers-tests/containers-tests.cabal") "tests" (root </> "infector/fixtures/upstream/containers" </> file) name

withTestSetting :: String -> String -> IO a -> IO a
withTestSetting key value action = do
    previous <- lookupEnv key
    bracket_ (setEnv key value) (maybe (unsetEnv key) (setEnv key) previous) action

withFixtureSuite :: FilePath -> FilePath -> FilePath -> String -> [String] -> (Text -> IO ()) -> IO ()
withFixtureSuite description sources fixture name dependencies check = do
    let package = takeBaseName description
        file = takeFileName fixture
        source = takeDirectory description </> sources </> file
        packages = intercalate ", " ("base" : package : dependencies)
        stanza = unlines ["", "test-suite " <> name, "  type: exitcode-stdio-1.0", "  main-is: " <> file, "  hs-source-dirs: " <> sources, "  build-depends: " <> packages, "  default-language: Haskell2010"]
    bracket (Bytes.readFile description) (Bytes.writeFile description) $ \_ ->
        bracket_ (copyFile fixture source) (removeFile source) $ do
            appendFile description stanza
            check (Text.pack (package <> ":test:" <> name))

-- | Read the independently compiled public and test libraries from Cabal's build plan.
checkLibraryManifests :: FilePath -> FilePath -> Text -> IO ()
checkLibraryManifests project relativeModule identifier = do
    plan <- either (fail . show) pure . decodeBuildPlan =<< Bytes.readFile (planPath project)
    let libraries = [(unitPackageName unit, directory) | unit <- planUnits plan, LibraryComponent `elem` map componentName (unitComponents unit), Just directory <- [unitDistDir unit]]
    mapM_ (checkLibrary libraries) ["containers", "containers-tests"]
  where
    checkLibrary libraries package = do
        directory <- maybe (fail ("missing library " <> Text.unpack package)) pure (lookup package libraries)
        manifest <- either (fail . show) pure . decodeManifest =<< Bytes.readFile (directory </> "build" </> relativeModule <> ".hi.infector.json")
        let source = sourceFilePath (manifestSource manifest)
        case manifestOutcome manifest of
            Instrumented sites | identifier `elem` map (Protocol.renderMutantId . mutantRecordId source) (instrumentationMutants sites) -> pure ()
            _ -> fail ("missing " <> Text.unpack identifier <> " in " <> Text.unpack package)

checkPlainSuites :: FilePath -> Int -> IO ()
checkPlainSuites project count = do
    _ <- run project "cabal" ["build", "all:tests"] ExitSuccess
    plan <- either (fail . show) pure . decodeBuildPlan =<< Bytes.readFile (project </> "dist-newstyle/cache/plan.json")
    let suites = localTestSuites plan
    unless (length suites == count) (fail ("unexpected plain suite count: " <> show (length suites)))
    void (cabalTest project ["all"] ExitSuccess)

cabalTest :: FilePath -> [String] -> ExitCode -> IO String
cabalTest project targets = run project "cabal" (["test", "--jobs=1", "--test-show-details=direct"] <> targets)

-- | The directory of a campaign and the report it wrote.
type RunReport :: Type
data RunReport = RunReport FilePath Report

{- | A campaign keeps earlier directories when the journal still names their runs.
Find the directory that the command adds, even when no suite runs.
-}
campaign :: FilePath -> FilePath -> [String] -> ExitCode -> IO (String, FilePath)
campaign project infector arguments expected = do
    let directory = runsDirectory project
    exists <- doesDirectoryExist directory
    earlier <- if exists then listDirectory directory else pure []
    output <- run project infector ("run" : arguments) expected
    entries <- listDirectory directory
    case filter (`notElem` earlier) entries of
        [current] -> pure (output, directory </> current)
        added -> fail ("expected one new run directory, found " <> show added)

-- | Check the reported edit and its verdict, including an empty run map when no suite reached it.
replay :: FilePath -> FilePath -> [String] -> FilePath -> Text -> Int -> Int -> Text -> Text -> MutantStatus -> Maybe Text -> IO (Mutant, String, RunReport)
replay project infector options path identifier line column original replacement status suite = do
    let reportFile = project </> "upstream-report.json"
        command = unwords (["infector", "run"] <> options <> ["--mutant", Text.unpack identifier])
        expectedExit = case status of
            Killed -> ExitSuccess
            Equivalent -> ExitSuccess
            Duplicate -> ExitSuccess
            Ignored -> ExitSuccess
            Survived -> ExitFailure 1
            NotReached -> ExitFailure 1
            NotActivated -> ExitFailure 2
            Timeout -> ExitFailure 2
            OutputLimit -> ExitFailure 2
    (output, directory) <- campaign project infector (["--mutant", Text.unpack identifier, "--report", "json=" <> reportFile] <> options) expectedExit
    unless (command `elem` lines output) (fail ("missing replay command: " <> command <> "\n" <> tailOutput output))
    report <- readReport reportFile >>= either fail pure
    case [(reportedPath file, mutant) | file <- reportFiles report, mutant <- reportedMutants file] of
        [(file, mutant)]
            | file == path
            , mutantId mutant == identifier
            , mutantSpan mutant == SourceSpan line column line (column + Text.length original)
            , mutantOriginal mutant == original
            , mutantReplacement mutant == replacement
            , mutantStatus mutant == status
            , maybe (Map.null (mutantRuns mutant)) (\name -> Map.lookup name (mutantRuns mutant) == Just status) suite -> do
                putStrLn (path <> ":" <> show line <> " " <> Text.unpack identifier <> " " <> show status <> foldMap ((" " <>) . Text.unpack) suite)
                pure (mutant, output, RunReport directory report)
        _ -> fail ("unexpected upstream report for " <> Text.unpack identifier <> "\n" <> tailOutput output)

activeOutput :: String -> IO String
activeOutput terminal = case [path | line <- lines terminal, Just path <- [Text.stripPrefix "Test stdout: " (Text.pack line)]] of
    [path] -> readFile (Text.unpack path)
    _ -> fail ("missing detecting suite output\n" <> tailOutput terminal)

-- | Compare the named suite's assertion in the plain build and the inactive switch build.
compareBaseline :: FilePath -> RunReport -> Text -> [String] -> IO ()
compareBaseline project (RunReport directory report) suite witnesses = do
    plain <- cabalTest project [Text.unpack suite] ExitSuccess
    case elemIndex suite (map suiteId (reportSuites report)) of
        Just index -> do
            inactive <- readFile (baselineOutputStandardOutput (baselineOutputPaths directory (index + 1)))
            mapM_ (\witness -> mapM_ (`containsWords` witness) [plain, inactive]) witnesses
        Nothing -> fail ("missing baseline for " <> Text.unpack suite)

-- | Apply the reported edit and compare the same assertion with the active build.
comparePatch :: FilePath -> FilePath -> Text -> String -> Text -> ExitCode -> [String] -> IO ()
comparePatch project path identifier terminal suite expected witness = do
    report <- readReport (project </> "upstream-report.json") >>= either fail pure
    record <- case [mutant | file <- reportFiles report, reportedPath file == path, mutant <- reportedMutants file, mutantId mutant == identifier] of
        [mutant] -> pure mutant
        _ -> fail "the reported patch is missing"
    let target = project </> path
        position = mutantSpan record
    original <- Bytes.readFile target
    source <- maybe (fail "invalid upstream source encoding") pure (sourceText original)
    site <- either (fail . show) pure (Protocol.sourceSpan (spanStartLine position) (spanStartColumn position) (spanEndLine position) (spanEndColumn position))
    let before = mutantOriginal record
        after = mutantReplacement record
    (oldLine, newLine) <- maybe (fail "the patch does not match the source line") pure (patchLine source site before after)
    mapM_ (contains terminal . Text.unpack) ["- " <> oldLine, "+ " <> newLine]
    patched <- either (fail . show) pure (patchSpan source site before after)
    bracket_ (Bytes.writeFile target (encodeUtf8 patched)) (Bytes.writeFile target original) $ do
        output <- cabalTest project [Text.unpack suite] expected
        mapM_ (containsWords output) witness

containsWords :: String -> String -> IO ()
containsWords output = contains (unwords (words output))

contains :: String -> String -> IO ()
contains output expected = unless (expected `isInfixOf` output) (fail ("missing " <> show expected <> "\n" <> tailOutput output))

run :: FilePath -> FilePath -> [String] -> ExitCode -> IO String
run directory tool arguments expected = do
    putStrLn (unwords (tool : arguments))
    start <- getMonotonicTimeNSec
    (code, out, err) <- readCreateProcessWithExitCode (proc tool arguments){cwd = Just directory} ""
    end <- getMonotonicTimeNSec
    printf "Elapsed %.3f s\n" (fromIntegral (end - start) / 1e9 :: Double)
    let output = out <> err
    unless (code == expected) (fail (show code <> "\n" <> tailOutput output))
    pure output

tailOutput :: String -> String
tailOutput = unlines . reverse . take 60 . reverse . lines
