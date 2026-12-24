{-# LANGUAGE OverloadedStrings #-}

{- | The acceptance test of one campaign: infector builds a copy of the plain fixture once and runs its suite without an active mutant.
It then runs each reached mutant in a fresh process and reports one result per mutant.
The fixture's library has one plus that its suite detects, one that its suite evaluates without noticing the swap, and one in a function that its suite never calls.
-}
module Main (main) where

import BoundaryCampaign (boundaryTests)
import BundledCampaign (bundledTests)
import CabalShim (CabalInvocation (invocationArguments, invocationDirectory), CabalShim (shimDirectory), installCabalShim, recordedInvocations)
import CapturedRun (CapturedRun (runExitCode, runStandardError, runStandardOutput), describeRun, runCaptured)
import Control.Exception (onException)
import Control.Monad (filterM, unless, when)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit)
import Data.Foldable (traverse_)
import Data.Kind (Type)
import Data.List (intercalate, isInfixOf, isPrefixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import EnumerationCampaign (enumerationTests)
import FixtureGit (isolateFixtureRepositories)
import FixtureTree (TreeDigest, copyFixture, describeTreeChanges, digestTree)
import GHC.Stack (HasCallStack)
import GitSelection (gitSelectionTests)
import NativeReport (
    Mutant (mutantId, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantStatus),
    MutantStatus (Killed, NotReached, Survived),
    Report (reportFiles, reportFormat, reportFormatNumber, reportSuites, reportSummary),
    ReportedFile (reportedMutants, reportedPath),
    SourceSpan (SourceSpan),
    SuiteRecord (suiteCabalEnvironment, suiteExecutable, suiteId, suiteWorkingDirectory),
    Summary (
        Summary,
        summaryExitCode,
        summaryIgnored,
        summaryKilled,
        summaryNotActivated,
        summaryNotReached,
        summaryOutputLimit,
        summarySurvived,
        summaryTimeout
    ),
    readReport,
 )
import PluginBuild (PluginBuild (pluginPackageDb, pluginUnitId), locatePluginBuild)
import ProjectCampaign (projectTests)
import ProofCampaign (proofCampaignTests)
import StrykerCampaign (strykerTests)
import System.Directory (
    canonicalizePath,
    doesDirectoryExist,
    doesFileExist,
    findExecutable,
    getCurrentDirectory,
    listDirectory,
    makeAbsolute,
    pathIsSymbolicLink,
    removeDirectoryRecursive,
 )
import System.Environment (getEnvironment, getExecutablePath)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (equalFilePath, getSearchPath, searchPathSeparator, (</>))
import System.IO (hPutStrLn, stderr)
import System.IO.Temp (createTempDirectory, getCanonicalTemporaryDirectory)
import Test.Tasty (TestTree, defaultIngredients, defaultMainWithIngredients, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tasty.Ingredients (Ingredient (TestManager), tryIngredients)
import Test.Tasty.Options (OptionSet, lookupOption, setOption, singleOption)
import Test.Tasty.Patterns.Printer (printAwkExpr)
import Test.Tasty.Patterns.Types (Expr (Or))
import Test.Tasty.Runners (TestPattern (TestPattern), parseTestPattern, testsNames)

main :: IO ()
main = do
    isolateFixtureRepositories
    defaultMainWithIngredients (refuseEmptySelection : defaultIngredients) (testGroup "infector end to end" [selectionTest, ownSelectionTest, campaignTests])

{- | The entry point's own refusal, which runs without a campaign.
The test leaves the refusal unrun, so its line on standard error stays out of the report of a passing run.
-}
selectionTest :: TestTree
selectionTest =
    testCase "takes a run in which one alternative of its pattern matches no test" $
        isJust (tryIngredients [refuseEmptySelection] selection (testCase "carried" (pure ()))) @?= True
  where
    selection :: OptionSet
    selection = maybe mempty singleOption (parseTestPattern "/carried/ || /a name that no test carries/")

{- | The refusal through the entry point itself: this executable, started with a pattern of which one alternative matches no test, ends with status 1 and names that alternative.
The other alternative selects the test above, so an entry point that passes the run to tasty's own reporter runs that test alone and ends with status 0.
-}
ownSelectionTest :: TestTree
ownSelectionTest =
    testCase "ends its own run with status 1 and names the alternative that matches no test" $ do
        executable <- getExecutablePath
        directory <- getCurrentDirectory
        run <- runCaptured directory executable ["--pattern", "/takes a run in which one alternative/ || /a name that no test carries/"] =<< getEnvironment
        (runExitCode run, Text.lines (runStandardError run)) @?= (ExitFailure 1, ["The pattern /a name that no test carries/ matches no test."])

-- | The campaigns, which share one run of infector on a copy of the plain fixture.
campaignTests :: TestTree
campaignTests =
    withResource startCampaign (removeDirectoryRecursive . campaignScratch) $ \campaign ->
        testGroup
            "infector run on a copy of the plain fixture"
            [ testCase "exits with status 1, because one mutant survived and another was never reached" (exitsWithStatusOne =<< campaign)
            , testCase "reports each mutant of the library with its result and the summary" (reportsEachMutant =<< campaign)
            , testCase "leaves every file of the project outside dist-infector unchanged" (leavesProjectUnchanged =<< campaign)
            , testCase "builds the project with exactly one build that loads the plugin" (buildsOnce =<< campaign)
            , testCase "names a suite that fails with the killed mutant active and passes without it" (replaysKilledMutant =<< campaign)
            , testCase "leaves no marker of its environment below dist-infector/infector, in the report, or on either stream, and finds a value that cabal set" (leavesNoMarker =<< campaign)
            , proofCampaignTests
            , strykerTests
            , boundaryTests
            , enumerationTests
            , projectTests
            , gitSelectionTests
            , bundledTests
            ]

{- | Takes the run when an alternative of its pattern matches no test and fails it, and leaves every other run to the next ingredient.
The tasks that run this suite with another compiler name their tests, and tasty's own reporter passes a run of 0 tests.
The alternatives are the operands of @||@ at the top of the pattern, so a task that names two tests fails when either name is gone.
The policy suites hold the same ingredient with its tests, in a module that this package can't list.
-}
refuseEmptySelection :: Ingredient
refuseEmptySelection = TestManager [] $ \options tree ->
    let TestPattern chosen = lookupOption options
        matchesNone alternative = null (testsNames (setOption (TestPattern alternative) options) tree)
     in case filter matchesNone (maybe [Nothing] (map Just . alternatives) chosen) of
            [] -> Nothing
            unmatched -> Just (False <$ traverse_ (hPutStrLn stderr . refusal) unmatched)
  where
    alternatives :: Expr -> [Expr]
    alternatives (Or left right) = alternatives left <> alternatives right
    alternatives expression = [expression]

    refusal :: Maybe Expr -> String
    refusal = maybe "The suite holds no test." (\expression -> "The pattern " <> printAwkExpr expression <> " matches no test.")

-- | One run of infector on a copy of the plain fixture, and what the assertions inspect after it.
type Campaign :: Type
data Campaign = Campaign
    { campaignScratch :: FilePath
    -- ^ The canonical scratch directory that holds the copy, the report, and the cabal stand-in.
    , campaignProject :: FilePath
    -- ^ The canonical path of the fixture copy.
    , campaignPlugin :: PluginBuild
    , campaignInheritedEnvironment :: [(String, String)]
    -- ^ The environment of this suite without any variable whose name starts with @INFECTOR_@.
    , campaignSites :: [(SourceSpan, MutantStatus)]
    -- ^ The span of each plus in the fixture's library with the result that its mutant must have.
    , campaignRun :: CapturedRun
    , campaignReport :: Either String Report
    , campaignTreeBefore :: TreeDigest
    , campaignTreeAfter :: TreeDigest
    , campaignInvocations :: [CabalInvocation]
    }

startCampaign :: IO Campaign
startCampaign = do
    packageDirectory <- getCurrentDirectory
    isInfectorPackage <- doesFileExist (packageDirectory </> "infector.cabal")
    unless isInfectorPackage . assertFailure $
        "the end-to-end suite must run from the infector package directory, not " <> packageDirectory
    let fixture = packageDirectory </> "fixtures" </> "e2e" </> "plain"
    fixturePresent <- doesDirectoryExist fixture
    unless fixturePresent (assertFailure ("missing fixture directory " <> fixture))
    infector <- executableOnSearchPath "infector" "cabal puts it there because the suite names it in build-tool-depends"
    realCabal <- executableOnSearchPath "cabal" "the fixture build needs it"
    plugin <- locatePluginBuild
    inherited <- filter (not . isPrefixOf "INFECTOR_" . fst) <$> getEnvironment
    searchPath <- getSearchPath
    scratch <- canonicalizePath =<< (`createTempDirectory` "infector-e2e") =<< getCanonicalTemporaryDirectory
    let project = scratch </> "project"
        reportPath = scratch </> "report.json"
        runCampaign = do
            copyFixture fixture project
            sites <- locateSites project
            before <- digestTree [instrumentedBuildDirectory] project
            shim <- installCabalShim realCabal scratch
            let environment =
                    ("PATH", intercalate [searchPathSeparator] (shimDirectory shim : searchPath <> [markerSegment]))
                        : (markerName, markerValue)
                        : filter ((`notElem` ["PATH", markerName]) . fst) inherited
            run <-
                runCaptured
                    project
                    infector
                    [ "run"
                    , "--plugin-package-db"
                    , pluginPackageDb plugin
                    , "--plugin-unit-id"
                    , pluginUnitId plugin
                    , "--report"
                    , "json=" <> reportPath
                    ]
                    environment
            Campaign scratch project plugin inherited sites run
                <$> readReport reportPath
                <*> pure before
                <*> digestTree [instrumentedBuildDirectory] project
                <*> recordedInvocations shim
    runCampaign `onException` removeDirectoryRecursive scratch

-- | A variable that the campaign's environment holds beside the suite's own, whose value no output of the campaign may hold.
markerName, markerValue :: String
markerName = "E2E_LEAK_MARKER"
markerValue = "e2e-leak-marker-value"

-- | A segment at the end of the campaign's search path, which no output of the campaign may hold either.
markerSegment :: FilePath
markerSegment = "/work/e2e-leak-marker-segment"

-- | The absolute path of an executable on this suite's search path, which must exist.
executableOnSearchPath :: String -> String -> IO FilePath
executableOnSearchPath name reason =
    findExecutable name >>= maybe (assertFailure (name <> " is not on the search path, but " <> reason)) makeAbsolute

-- | The build directory of infector in a project, the only place where a run may write.
instrumentedBuildDirectory :: FilePath
instrumentedBuildDirectory = "dist-infector"

-- | The fixture's only mutable source file, relative to the project root.
mutableSource :: FilePath
mutableSource = "src" </> "Layout.hs"

-- | The equation of each function in the fixture's library, with the result that the mutant of its plus must have.
siteEquations :: [(Text, MutantStatus)]
siteEquations =
    [ ("rowWidth left right = left + right", Killed)
    , ("paddedWidth content padding = content + padding", Survived)
    , ("stackHeight lower upper = lower + upper", NotReached)
    ]

-- | Finds the line of each equation, which must occur exactly once, and the span of its plus.
locateSites :: FilePath -> IO [(SourceSpan, MutantStatus)]
locateSites project = do
    sourceLines <- Text.lines . decodeUtf8Lenient <$> ByteString.readFile (project </> mutableSource)
    traverse (site sourceLines) siteEquations
  where
    site :: [Text] -> (Text, MutantStatus) -> IO (SourceSpan, MutantStatus)
    site sourceLines (equation, status) =
        case [number | (number, line) <- zip [1 ..] sourceLines, line == equation] of
            [number] ->
                let column = Text.length (fst (Text.breakOn " + " equation)) + 2
                 in pure (SourceSpan number column number (column + 1), status)
            numbers -> assertFailure (mutableSource <> " holds " <> show equation <> " on the lines " <> show numbers <> " instead of exactly one")

-- | Fails with a message followed by the description of the infector run.
failWith :: (HasCallStack) => Campaign -> String -> IO a
failWith campaign message = assertFailure (message <> "\n\ninfector run\n" <> describeRun (campaignRun campaign))

reportOf :: (HasCallStack) => Campaign -> IO Report
reportOf campaign = either (failWith campaign) pure (campaignReport campaign)

exitsWithStatusOne :: Campaign -> Assertion
exitsWithStatusOne campaign =
    unless (runExitCode (campaignRun campaign) == ExitFailure 1) $
        failWith campaign "expected exit status 1"

reportsEachMutant :: Campaign -> Assertion
reportsEachMutant campaign = do
    report <- reportOf campaign
    unless ((reportFormat report, reportFormatNumber report) == ("infector-report", 2)) . failWith campaign $
        "expected the format infector-report with format number 2, but the report has " <> show (reportFormat report, reportFormatNumber report)
    let mutants = [(reportedPath file, mutant) | file <- reportFiles report, mutant <- reportedMutants file]
        observed, expected :: [(FilePath, SourceSpan, Text, Text, Text, MutantStatus)]
        observed =
            sort
                [ (path, mutantSpan mutant, mutantOperator mutant, mutantOriginal mutant, mutantReplacement mutant, mutantStatus mutant)
                | (path, mutant) <- mutants
                ]
        expected =
            sort [(mutableSource, sourceSpan, "arithmetic-operator", "+", "-", status) | (sourceSpan, status) <- campaignSites campaign]
    unless (observed == expected) . failWith campaign $
        "expected the mutants\n" <> unlines (map show expected) <> "but the report lists\n" <> unlines (map show observed)
    let ids = map (mutantId . snd) mutants
    unless (all isMutantId ids && Set.size (Set.fromList ids) == length ids) . failWith campaign $
        "expected distinct mutant ids of 16 lowercase hexadecimal digits, but the report lists " <> show ids
    let expectedSummary =
            Summary
                { summaryKilled = 1
                , summarySurvived = 1
                , summaryNotReached = 1
                , summaryNotActivated = 0
                , summaryTimeout = 0
                , summaryOutputLimit = 0
                , summaryIgnored = 0
                , summaryExitCode = 1
                }
    unless (reportSummary report == expectedSummary) . failWith campaign $
        "expected the summary " <> show expectedSummary <> ", but the report has " <> show (reportSummary report)
  where
    isMutantId :: Text -> Bool
    isMutantId candidate = Text.length candidate == 16 && Text.all (\digit -> isDigit digit || (digit >= 'a' && digit <= 'f')) candidate

leavesProjectUnchanged :: Campaign -> Assertion
leavesProjectUnchanged campaign = do
    let changes = describeTreeChanges (campaignTreeBefore campaign) (campaignTreeAfter campaign)
    unless (null changes) . failWith campaign $
        "expected no change outside " <> instrumentedBuildDirectory <> ", but found\n" <> unlines changes

buildsOnce :: Campaign -> Assertion
buildsOnce campaign = do
    let project = campaignProject campaign
        plugin = campaignPlugin campaign
        invocations = campaignInvocations campaign
    arguments <- case [args | invocation <- invocations, equalFilePath project (invocationDirectory invocation), let args = invocationArguments invocation, command : _ <- [args], command `elem` ["test", "build"], "--dry-run" `notElem` args] of
        [single] -> pure single
        _ -> failWith campaign ("expected exactly one build in " <> project <> ", but the stand-in recorded " <> show invocations)
    let expectations =
            [ prefixed "--builddir"
            , prefixed "--test-wrapper="
            , ("registered plugin library", \argument -> "--ghc-option=-fplugin-library=" `isPrefixOf` argument && (";" <> pluginUnitId plugin <> ";Infector.Plugin;") `isInfixOf` argument)
            , prefixed "--ghc-option=-fplugin-opt=Infector.Plugin:"
            , exactly "--ghc-option=-fplugin-trustworthy"
            ]
        unmet = [description | (description, matches) <- expectations, length (filter matches arguments) /= 1]
    when (any ("--ghc-option=-package-db=" `isPrefixOf`) arguments) (failWith campaign "the plugin database entered the project's package search path")
    unless (null unmet) . failWith campaign $
        "expected exactly one cabal argument for each of " <> show unmet <> ", but the invocation has " <> show arguments
  where
    prefixed :: String -> (String, String -> Bool)
    prefixed prefix = (prefix <> "...", isPrefixOf prefix)

    exactly :: String -> (String, String -> Bool)
    exactly argument = (argument, (== argument))

{- | The marker variable's value and the marker segment of the search path appear in no name and no bytes of a file below @dist-infector/infector@.
They appear neither in the report nor on either stream.
The positive control: the same search finds each value that cabal set for the suite, and the capture files below @dist-infector/infector@ hold it.
The search compares raw bytes, so the markers and the control values hold only characters that JSON writes unescaped.
A control value that needs an escape fails the test instead of passing it.
-}
leavesNoMarker :: Campaign -> Assertion
leavesNoMarker campaign = do
    report <- reportOf campaign
    controls <- case reportSuites report of
        [single] | not (Map.null (suiteCabalEnvironment single)) -> pure (map Text.unpack (Map.elems (suiteCabalEnvironment single)))
        suites -> failWith campaign ("expected one suite with a value that cabal set, but the report lists " <> show (map suiteId suites))
    entries <- entriesBelow (campaignProject campaign </> instrumentedBuildDirectory </> "infector")
    files <- filterM (\path -> (&&) <$> doesFileExist path <*> (not <$> pathIsSymbolicLink path)) entries
    contents <- traverse ByteString.readFile files
    reportBytes <- ByteString.readFile (campaignScratch campaign </> "report.json")
    let run = campaignRun campaign
        written = map (encodeUtf8 . Text.pack) entries <> contents
        channels = written <> [reportBytes, encodeUtf8 (runStandardOutput run), encodeUtf8 (runStandardError run)]
        foundIn :: [ByteString.ByteString] -> String -> Bool
        foundIn places value = any (ByteString.isInfixOf (encodeUtf8 (Text.pack value))) places
        leaked = filter (foundIn channels) [markerValue, markerSegment]
        missing = filter (\value -> not (foundIn channels value && foundIn written value)) controls
    unless (null leaked) . failWith campaign $ "expected no marker in any output, but found " <> show leaked
    unless (null missing) . failWith campaign $ "expected the search to find each value that cabal set, below dist-infector/infector too, but it missed " <> show missing

-- | The paths of every entry below a directory at any depth, without following a symbolic link.
entriesBelow :: FilePath -> IO [FilePath]
entriesBelow directory = do
    names <- listDirectory directory
    concat
        <$> traverse
            ( \name -> do
                let path = directory </> name
                link <- pathIsSymbolicLink path
                isDirectory <- doesDirectoryExist path
                if isDirectory && not link then (path :) <$> entriesBelow path else pure [path]
            )
            names

replaysKilledMutant :: Campaign -> Assertion
replaysKilledMutant campaign = do
    report <- reportOf campaign
    suite <- case reportSuites report of
        [single] | suiteId single == "layout:test:layout-test" -> pure single
        suites -> failWith campaign ("expected the one suite layout:test:layout-test, but the report lists " <> show (map suiteId suites))
    killed <- case [mutant | file <- reportFiles report, mutant <- reportedMutants file, mutantStatus mutant == Killed] of
        [single] -> pure single
        found -> failWith campaign ("expected one killed mutant, but the report lists " <> show (map mutantId found))
    let cabalEnvironment = Map.fromList [(Text.unpack name, Text.unpack value) | (name, value) <- Map.toList (suiteCabalEnvironment suite)]
        replay active =
            runCaptured
                (suiteWorkingDirectory suite)
                (suiteExecutable suite)
                []
                (Map.toList (Map.unions [Map.fromList active, cabalEnvironment, Map.fromList (campaignInheritedEnvironment campaign)]))
    activeRun <- replay [("INFECTOR_ACTIVE", Text.unpack (mutantId killed))]
    inactiveRun <- replay []
    unless (runExitCode activeRun /= ExitSuccess) . failWith campaign $
        "expected the suite to fail with the killed mutant active\n" <> describeRun activeRun
    unless (runExitCode inactiveRun == ExitSuccess) . failWith campaign $
        "expected the suite to pass without an active mutant\n" <> describeRun inactiveRun
