{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import AdvisoriesTests (advisoriesTests)
import CommandTests (commandTests)
import CommitMessageTests (commitMessageTests)
import CompilerDiagnosticsTests (compilerDiagnosticsTests)
import Data.Char (isAlphaNum, isUpper)
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (find, inits, sort, tails)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import FileDecisionTests (fileDecisionTests)
import GhcFreeComponentsTests (ghcFreeComponentsTests)
import GuardedIgnoresTests (guardedIgnoresTests)
import Harness (
    FixtureKind (AcceptedFixture, RejectedFixture),
    WarningConfiguration (RepositoryWarnings),
    assembleProject,
    assembleRepository,
    assertFindings,
    copyTree,
    fixture,
    locateEnvironment,
    withScratch,
 )
import Infector.Policy.Gate (
    Check (RunTool),
    Discovery (Absent, Present),
    Environment (Environment, repositoryRoot, toolSearchPath),
    Executable (Executable),
    Gate (gateChecks, gateDefaultTargets, gateName, gateRepairInvocations),
    GateName (gateNameText),
    Invocation (invocationArguments),
    Outcome (Completed, Unavailable),
    Output (Output),
    Rejection (EmptyCoverage, MissingTarget, MissingTool),
    Target (Target),
    Verdict (Accepted, Rejected),
    holds,
    judge,
 )
import Infector.Policy.Gates (corePurity, formatCabal, formatHaskell, gates, ghcFreeComponents, guardedIgnores, lint, listedTestSuites, outsidePackageRule, warnings, workflowSecurity, workflowSyntax)
import Infector.Policy.Run (discover, runGate)
import ReleaseAssetsTests (releaseAssetsTests)
import ReportTests (reportTests)
import RequiredTaskTests (requiredTaskTests)
import Selection (refusesOwnEmptySelection, runSelectedTests)
import SelectionTests (selectionTests)
import StagedPlanTests (stagedPlanTests)
import SuiteListTests (suiteListTests)
import SuiteRunTests (suiteRunTests)
import System.Directory (createDirectory, createDirectoryIfMissing, createFileLink, listDirectory, removeFile)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeExtension, (</>))
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

main :: IO ()
main =
    runSelectedTests $
        testGroup
            "gates"
            [ judgeTests
            , fileGateTests formatHaskell formatHaskellCases
            , fileGateTests formatCabal formatCabalCases
            , fileGateTests lint lintCases
            , fileGateTests corePurity corePurityCases
            , fileGateTests ghcFreeComponents ghcFreeComponentsCases
            , ghcFreeComponentsTests
            , localOption (mkTimeout 30000000) (fileGateTests listedTestSuites listedTestSuitesCases)
            , buildOutputTests
            , suiteListTests
            , suiteRunTests
            , warningsRefusalTests
            , compilerDiagnosticsTests
            , advisoriesTests
            , releaseAssetsTests
            , fileGateTests workflowSyntax workflowSyntaxCases
            , fileGateTests workflowSecurity workflowSecurityCases
            , fileGateTests guardedIgnores guardedIgnoresCases
            , guardedIgnoresTests
            , fileDecisionTests
            , commitMessageTests
            , commandTests
            , stagedPlanTests
            , reportTests
            , selectionTests
            , refusesOwnEmptySelection
            , repairTests
            , restrictionRunTests
            , requiredTaskTests
            , defaultTargetTests
            , publicModuleTests
            ]

{- | The command lines of @lint@ and @core-purity@: a run with every hint of the configuration, and a run of the restriction hints alone with @--show@.
The second run reports a restriction that a source suppresses, and the end-to-end suite runs both with the real HLint.
-}
restrictionRunTests :: TestTree
restrictionRunTests =
    testGroup
        "restriction-only runs"
        [ testCase "lint runs HLint with every hint, and then with the two restriction hints alone, shown where a source suppresses them" $ do
            environment <- locateEnvironment
            let hints = "--hint=" <> repositoryRoot environment </> ".hlint.yaml"
            map toolArguments (gateChecks lint environment ("A.hs" :| ["B.hs"]))
                @?= [Just [hints, "--", "A.hs", "B.hs"], Just ([hints] <> restrictionFlags <> ["--", "A.hs", "B.hs"])]
        , testCase "core-purity does the same over the core modules alone, with its own configuration" $ do
            environment <- locateEnvironment
            let hints = "--hint=" <> repositoryRoot environment </> "policy" </> "core-purity.yaml"
                core = "infector" </> "src" </> "Infector" </> "Core" </> "Score.hs"
            map toolArguments (gateChecks corePurity environment (core :| ["infector" </> "src" </> "Infector" </> "Adapter" </> "Store.hs"]))
                @?= [Just [hints, "--", core], Just ([hints] <> restrictionFlags <> ["--", core])]
        ]
  where
    restrictionFlags :: [String]
    restrictionFlags = ["--show", "--only=Avoid restricted function", "--only=Avoid restricted module"]

    toolArguments :: Check -> Maybe [String]
    toolArguments (RunTool invocation) = Just (invocationArguments invocation)
    toolArguments _ = Nothing

defaultTargetTests :: TestTree
defaultTargetTests =
    testGroup
        "default targets"
        [ testCase "the format, lint, and core-purity gates hold the module of the public library" $
            [gateNameText (gateName gate) | gate <- [formatHaskell, lint, corePurity], not (any (`holds` publicModule) (gateDefaultTargets gate))]
                @?= []
        , testCase "the format and lint gates hold the three scripts outside the packages" $
            [(gateNameText (gateName gate), script) | gate <- [formatHaskell, lint], script <- scripts, not (any (`holds` script) (gateDefaultTargets gate))]
                @?= []
        , testCase "a scratch copy of the repository holds every default target of every gate" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            repository <- assembleRepository environment scratch
            discoveries <- traverse (discover (Environment repository [])) (concatMap gateDefaultTargets gates)
            [target | Absent target <- discoveries] @?= []
        , testCase "a scratch copy of the repository holds every proof source beside the proof check" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            repository <- assembleRepository environment scratch
            copied <- listDirectory (repository </> "proof")
            shipped <- listDirectory (repositoryRoot environment </> "proof")
            sort copied @?= sort shipped
        , testCase "the gates of format, lint, and core purity hold every source and description of the packages outside the fixtures" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            repository <- assembleRepository environment scratch
            discoveries <- traverse (discover (Environment repository [])) [Target "infector", Target "policy"]
            [ (gateNameText (gateName gate), file)
              | (extension, checking) <- [(".hs", [formatHaskell, lint, corePurity]), (".cabal", [formatCabal])]
              , Present _ files <- discoveries
              , file <- files
              , takeExtension file == extension
              , not (any ((`holds` file) . Target) fixturesAndDocumentationLinks)
              , gate <- checking
              , not (any (`holds` file) (gateDefaultTargets gate))
              ]
                @?= []
        ]
  where
    publicModule :: FilePath
    publicModule = "infector" </> "public" </> "Infector.hs"

    scripts :: [FilePath]
    scripts = ["proof" </> "Check.hs", "docs" </> "haddock-links.hs", "docs" </> "haddock-driver.hs"]

    fixturesAndDocumentationLinks :: [FilePath]
    fixturesAndDocumentationLinks = ["infector" </> "fixtures", "infector" </> "plugin" </> "fixtures", "policy" </> "fixtures", "infector" </> "docs", "infector" </> "plugin" </> "docs"]

publicModuleTests :: TestTree
publicModuleTests =
    testGroup
        "public modules"
        [ testCase "the packaged campaign client imports no module of the project outside the two public libraries" $
            shipped hiddenModules ("policy" </> "fixtures" </> "distribution" </> "campaign-client" </> "Main.hs") >>= (@?= [])
        , testCase "the instructions that the package ships name no module of the project outside the two public libraries" $ do
            hidden <- packagedModules
            named <- traverse (shipped (namedModules hidden)) ["infector" </> "README.md", "infector" </> "docs" </> "README.md"]
            concat named @?= []
        , testCase "the package descriptions list the hidden modules and neither public module" $ do
            hidden <- packagedModules
            filter (`elem` hidden) ["Infector.Core.Report", "Infector.Ghc.Plugin", "Infector.Plugin.BuildFingerprint", "Infector.Policy.Gates", "Infector", "Infector.Plugin"]
                @?= ["Infector.Core.Report", "Infector.Ghc.Plugin", "Infector.Plugin.BuildFingerprint", "Infector.Policy.Gates"]
        , testCase "an import of a hidden module counts in every form of the import declaration" $
            hiddenModules
                ( Text.unlines
                    [ "import safe Infector.Core.Report (Report)"
                    , "import \"infector\" Infector.Core.Result"
                    , "    import qualified Infector.Adapter.Supervisor as Supervisor"
                    , "import Infector.Protocol.Digest(Digest)"
                    , "import {-# SOURCE #-} Infector.Core.Interruption"
                    , "import Infector.Plugin(identity)"
                    , "import Infector.Plugin.BuildFingerprint (buildFingerprint)"
                    , "import Infector (RunOptions(..))"
                    , "import splice qualified Infector.Adapter.GitDiff as GitDiff"
                    , "import quote Infector.Core.Workspace"
                    , "-- import Infector.Core.Pipeline"
                    ]
                )
                @?= [ "Infector.Core.Report"
                    , "Infector.Core.Result"
                    , "Infector.Adapter.Supervisor"
                    , "Infector.Protocol.Digest"
                    , "Infector.Core.Interruption"
                    , "Infector.Plugin.BuildFingerprint"
                    , "Infector.Adapter.GitDiff"
                    , "Infector.Core.Workspace"
                    ]
        , testCase "an import declaration that continues on the next line counts" $
            hiddenModules (Text.unlines ["import", "    Infector.Core.Report ()", "import qualified", "", "    Infector.Core.Result as Result"])
                @?= ["Infector.Core.Report", "Infector.Core.Result"]
        , testCase "a comment after an import declaration names no imported module" $
            hiddenModules (Text.unlines ["import Infector -- replaces Infector.Core.Report", "import Infector.Core.Result -- not Infector.Core.Pipeline"])
                @?= ["Infector.Core.Result"]
        , testCase "a comment between the words of an import declaration hides no module" $
            hiddenModules
                ( Text.unlines
                    [ "import {- explanation -} Infector.Core.Report ()"
                    , "import -- a note about {-"
                    , "    Infector.Core.Result"
                    , "import qualified {- one {- nested -} -} Infector.Adapter.Supervisor as Supervisor"
                    , "import{-# SOURCE #-}Infector.Core.Interruption"
                    , "import {- not -- a line comment -} Infector.Protocol.Digest"
                    ]
                )
                @?= ["Infector.Core.Report", "Infector.Core.Result", "Infector.Adapter.Supervisor", "Infector.Core.Interruption", "Infector.Protocol.Digest"]
        , testCase "a comment that holds an import line names no module, and an import after a comment's end counts" $
            hiddenModules
                ( Text.unlines
                    [ "{-"
                    , "import Infector.Core.Report"
                    , "-}"
                    , "module Main where {- one"
                    , "two -} import Infector.Core.Result"
                    , "opening = \"{-\""
                    , "import Infector.Core.Pipeline"
                    , "escaped = \"\\\" {-\""
                    , "import Infector.Core.Interruption"
                    , "closing = \"-}\""
                    ]
                )
                @?= ["Infector.Core.Result", "Infector.Core.Pipeline", "Infector.Core.Interruption"]
        , testCase "a comment that never ends hides no import" $
            hiddenModules (Text.unlines ["{- never closed", "import Infector.Core.Report"])
                @?= ["Infector.Core.Report"]
        , testCase "a module of the project counts wherever the instructions name it, and a name inside the two public libraries doesn't" $
            namedModules
                ["Infector.Core.Report", "Infector.Ghc.Plugin", "Infector.Plugin.BuildFingerprint"]
                ( Text.unlines
                    [ "Import `Infector.Core.Report`, not `Infector.Plugin`."
                    , "ghc -e 'import Infector.Ghc.Plugin'"
                    , "It ships with Infector. See docs/Infector.html and call Infector.Plugin.identity."
                    , "A campaign takes Infector.RunOptions and writes Infector.Core.Report.Report."
                    , "The splice is Infector.Plugin.BuildFingerprint.buildFingerprint."
                    ]
                )
                @?= ["Infector.Core.Report", "Infector.Ghc.Plugin", "Infector.Core.Report", "Infector.Plugin.BuildFingerprint"]
        , testCase "a name counts as the longest hidden module that its whole parts spell" $ do
            namedModules ["Infector.Core", "Infector.Core.Report"] "Import Infector.Core.Report." @?= ["Infector.Core.Report"]
            namedModules ["Infector.Core.Report"] "Infector.Core.Reporter" @?= []
        ]
  where
    shipped :: (Text -> [Text]) -> FilePath -> IO [Text]
    shipped modules file = do
        environment <- locateEnvironment
        modules <$> Text.readFile (repositoryRoot environment </> file)

    packagedModules :: IO [Text]
    packagedModules =
        concat <$> traverse (shipped listedModules) ["infector" </> "infector.cabal", "infector" </> "plugin" </> "infector-plugin.cabal", "policy" </> "infector-policy.cabal"]

    listedModules :: Text -> [Text]
    listedModules description = [name | word <- nameWords description, name <- projectModule word, name `notElem` ["Infector", "Infector.Plugin"]]

    namedModules :: [Text] -> Text -> [Text]
    namedModules hidden document =
        [ name
        | word <- nameWords document
        , Just name <- [find (`elem` hidden) (reverse (Text.intercalate "." <$> inits (takeWhile capitalized (Text.splitOn "." word))))]
        ]
      where
        capitalized = any (isUpper . fst) . Text.uncons

    nameWords :: Text -> [Text]
    nameWords = Text.split (\character -> not (isAlphaNum character || character `elem` ['.', '_']))

    hiddenModules :: Text -> [Text]
    hiddenModules source =
        [ name
        | declaration : following <- tails (Text.lines (withoutComments source))
        , Just afterKeyword <- [Text.stripPrefix "import" (Text.stripStart declaration)]
        , not (any (moduleNameCharacter . fst) (Text.uncons afterKeyword))
        , name <- projectModule (importedModule (Text.unlines (afterKeyword : following)))
        , name `notElem` ["Infector", "Infector.Plugin"]
        ]

    importedModule :: Text -> Text
    importedModule text
        | Just package <- Text.stripPrefix "\"" start = importedModule (Text.drop 1 (Text.dropWhile (`notElem` ['"', '\n']) package))
        | word `elem` ["safe", "qualified", "splice", "quote"] = importedModule rest
        | otherwise = word
      where
        start = Text.stripStart text
        (word, rest) = Text.span moduleNameCharacter start

    withoutComments :: Text -> Text
    withoutComments = Text.pack . code . Text.unpack
      where
        code, string :: String -> String
        code ('{' : '-' : rest) = maybe ('{' : '-' : code rest) (' ' :) (block (1 :: Int) rest)
        code ('-' : '-' : rest) = code (dropWhile (/= '\n') rest)
        code ('"' : rest) = '"' : string rest
        code (character : rest) = character : code rest
        code [] = []
        string ('\\' : character : rest) = '\\' : character : string rest
        string (character : rest) = character : (if character `elem` ['"', '\n'] then code else string) rest
        string [] = []
        block :: Int -> String -> Maybe String
        block 0 rest = Just (code rest)
        block depth ('{' : '-' : rest) = block (depth + 1) rest
        block depth ('-' : '}' : rest) = block (depth - 1) rest
        block depth (character : rest) = ([character | character == '\n'] <>) <$> block depth rest
        block _ [] = Nothing

    moduleNameCharacter :: Char -> Bool
    moduleNameCharacter character = isAlphaNum character || character `elem` ['.', '_', '\'']

    projectModule :: Text -> [Text]
    projectModule name = [name | name == "Infector" || "Infector." `Text.isPrefixOf` name]

repairTests :: TestTree
repairTests =
    testGroup
        "gateRepairInvocations"
        [ testCase "defines a repair for exactly the two format gates" $
            [gateNameText (gateName gate) | gate <- gates, isJust (gateRepairInvocations gate)]
                @?= ["format-haskell", "format-cabal"]
        ]

judgeTests :: TestTree
judgeTests =
    testGroup
        "judge"
        [ testCase "accepts a successful exit whatever the tool printed" $
            judge (Completed ExitSuccess (Output "Up to date\n" "note: cached\n")) @?= Accepted
        , testCase "rejects a failing exit and keeps standard output and standard error" $
            assertFindings
                ["reported on standard output", "reported on standard error"]
                (judge (Completed (ExitFailure 1) (Output "reported on standard output\n" "reported on standard error\n")))
        , testCase "rejects an unavailable executable as a missing tool" $
            judge (Unavailable (Executable "fourmolu")) @?= Rejected (MissingTool (Executable "fourmolu"))
        ]

-- | A rejected fixture case and the fragments its diagnostic must contain.
type RejectedCase :: Type
data RejectedCase = RejectedCase FilePath [Text]

-- | The fixture cases and boundary inputs of a gate that checks individual files.
type FileGateCases :: Type
data FileGateCases = FileGateCases
    { rejectedCases :: [RejectedCase]
    , acceptedCases :: NonEmpty FilePath
    , uncoveredFile :: (FilePath, Text)
    -- ^ A file that the gate does not cover, with its content.
    , requiredTool :: Maybe Executable
    }

fileGateTests :: Gate -> FileGateCases -> TestTree
fileGateTests gate cases =
    testGroup (Text.unpack (gateNameText (gateName gate))) $
        map rejectedTest (rejectedCases cases)
            <> map acceptedTest (NonEmpty.toList (acceptedCases cases))
            <> [emptyCoverageTest, missingTargetTest]
            <> foldMap (pure . missingToolTest) (requiredTool cases)
  where
    rejectedTest (RejectedCase name fragments) =
        testCase ("rejects " <> name <> " and names it") $ do
            environment <- locateEnvironment
            directory <- fixture environment gate RejectedFixture name
            runGate environment gate [Target directory] >>= assertFindings fragments
    acceptedTest name =
        testCase ("accepts " <> name) $ do
            environment <- locateEnvironment
            directory <- fixture environment gate AcceptedFixture name
            verdict <- runGate environment gate [Target directory]
            verdict @?= Accepted
    emptyCoverageTest =
        testCase "rejects targets without a covered input as empty coverage" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            let (fileName, content) = uncoveredFile cases
            Text.writeFile (scratch </> fileName) content
            verdict <- runGate environment gate [Target scratch]
            verdict @?= Rejected EmptyCoverage
    missingTargetTest =
        testCase "rejects a target that does not exist" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            accepted <- fixture environment gate AcceptedFixture (NonEmpty.head (acceptedCases cases))
            let absent = Target (scratch </> "absent")
            verdict <- runGate environment gate [absent, Target accepted]
            verdict @?= Rejected (MissingTarget absent)
    missingToolTest executable =
        testCase "rejects as a missing tool when the tool search path lacks it" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            accepted <- fixture environment gate AcceptedFixture (NonEmpty.head (acceptedCases cases))
            verdict <- runGate environment{toolSearchPath = [scratch]} gate [Target accepted]
            verdict @?= Rejected (MissingTool executable)

haskellModule :: (FilePath, Text)
haskellModule = ("Main.hs", "module Main (main) where\n\nmain :: IO ()\nmain = pure ()\n")

plainNotes :: (FilePath, Text)
plainNotes = ("notes.txt", "Scoreboard notes\n")

formatHaskellCases :: FileGateCases
formatHaskellCases =
    FileGateCases
        { rejectedCases = [RejectedCase "irregular-spacing" ["Scoreboard.hs"]]
        , acceptedCases = "canonical-layout" :| []
        , uncoveredFile = plainNotes
        , requiredTool = Just (Executable "fourmolu")
        }

formatCabalCases :: FileGateCases
formatCabalCases =
    FileGateCases
        { rejectedCases = [RejectedCase "irregular-layout" ["scoreboard.cabal"]]
        , acceptedCases = "canonical-layout" :| []
        , uncoveredFile = haskellModule
        , requiredTool = Just (Executable "cabal-gild")
        }

lintCases :: FileGateCases
lintCases =
    FileGateCases
        { rejectedCases =
            [ RejectedCase "concat-of-map" ["Wordlist.hs"]
            , RejectedCase "read-float" ["Measurement.hs", "readFloat", "HSEC-2023-0007"]
            , RejectedCase "number-lexer" ["Exponent.hs", "Text.Read.Lex", "numberToRational", "HSEC-2023-0007"]
            ]
        , acceptedCases = "concat-map" :| ["text-decimal", "read-maybe"]
        , uncoveredFile = plainNotes
        , requiredTool = Just (Executable "hlint")
        }

corePurityCases :: FileGateCases
corePurityCases =
    FileGateCases
        { rejectedCases =
            [ RejectedCase "system-io" ["ConsoleReport.hs", "System.IO"]
            , RejectedCase "system-io-unsafe" ["HiddenEffect.hs", "System.IO.Unsafe"]
            , RejectedCase "system-process" ["ProcessLaunch.hs", "System.Process"]
            , RejectedCase "system-directory" ["SourceListing.hs", "System.Directory"]
            , RejectedCase "system-environment" ["ArgumentReader.hs", "System.Environment"]
            , RejectedCase "system-exit" ["EarlyExit.hs", "System.Exit"]
            , RejectedCase "data-ioref" ["MutableCounter.hs", "Data.IORef"]
            , RejectedCase "control-concurrent" ["ForkedWorker.hs", "Control.Concurrent"]
            , RejectedCase "control-concurrent-mvar" ["SharedTally.hs", "Control.Concurrent.MVar"]
            , RejectedCase "data-time-clock" ["Timestamp.hs", "Data.Time.Clock"]
            , RejectedCase "system-random" ["RandomPick.hs", "System.Random"]
            , RejectedCase "debug-trace" ["TracedScore.hs", "Debug.Trace"]
            , RejectedCase "data-time" ["RunClock.hs", "Data.Time"]
            , RejectedCase "data-time-clock-posix" ["EpochStamp.hs", "Data.Time.Clock.POSIX"]
            , RejectedCase "system-timeout" ["BoundedRun.hs", "System.Timeout"]
            , RejectedCase "system-directory-os-path" ["HomeProbe.hs", "System.Directory.OsPath"]
            , RejectedCase "ghc-io" ["BackdoorEffect.hs", "GHC.IO"]
            , RejectedCase "ghc-conc" ["WorkerCount.hs", "GHC.Conc"]
            , RejectedCase "foreign-ptr" ["CallbackRelease.hs", "Foreign.Ptr"]
            , RejectedCase "control-monad-io-class" ["LiftedAction.hs", "Control.Monad.IO.Class"]
            , RejectedCase "control-exception" ["GuardedRun.hs", "Control.Exception"]
            , RejectedCase "prelude-put-str-ln" ["SurvivorReport.hs", "putStrLn"]
            , RejectedCase "prelude-read-file" ["ManifestLoad.hs", "readFile"]
            ]
        , acceptedCases = "pure-core" :| ["effectful-adapter", "nearby-pure-imports", "prelude-like-names"]
        , uncoveredFile = plainNotes
        , requiredTool = Nothing
        }

{- | The accepted layouts list @ghc@ only in the components where the rule accepts it, and they list @ghc-prim@ and @infector-plugin:ghc-api@ elsewhere.
A rule that matched the package name @ghc@ as a prefix or a substring would refuse them.
Each refused layout has one forbidden dependency, and its diagnostic must name the file, the component, and the package.
-}
ghcFreeComponentsCases :: FileGateCases
ghcFreeComponentsCases =
    FileGateCases
        { rejectedCases =
            [ RejectedCase "plugin-public-library-lists-ghc" ["infector-plugin.cabal", "library", "ghc"]
            , RejectedCase "plugin-protocol-lists-ghc-in-a-conditional" ["infector-plugin.cabal", "library protocol", "ghc"]
            , RejectedCase "plugin-fast-suite-lists-ghc-through-a-common-stanza" ["infector-plugin.cabal", "infector-plugin-test", "ghc"]
            , RejectedCase "tool-library-lists-plugin" ["infector.cabal", "library", "infector-plugin"]
            , RejectedCase "tool-protocol-lists-plugin-protocol" ["infector.cabal", "library protocol", "infector-plugin"]
            , RejectedCase "tool-executable-lists-plugin" ["infector.cabal", "executable infector", "infector-plugin"]
            , RejectedCase "tool-suite-lists-ghc" ["infector.cabal", "infector-test", "ghc"]
            , RejectedCase "unparsable-description" ["infector.cabal"]
            , RejectedCase "renamed-package" ["infector.cabal", "infector-cli"]
            , RejectedCase "plugin-protocol-lists-ghc-only-in-an-else-branch" ["infector-plugin.cabal", "library protocol"]
            , RejectedCase "plugin-foreign-library-and-benchmark-list-ghc" ["infector-plugin.cabal", "foreign-library infector-shim", "benchmark infector-plugin-bench"]
            , RejectedCase "tool-library-lists-ghc-and-plugin" ["infector.cabal", "infector-plugin"]
            , RejectedCase "tool-foreign-library-lists-plugin" ["infector.cabal", "foreign-library infector-bridge"]
            , RejectedCase "plugin-fast-suite-lists-ghc-api" ["infector-plugin.cabal", "test-suite infector-plugin-test lists infector-plugin:ghc-api"]
            , RejectedCase "plugin-protocol-lists-ghc-api-only-in-an-else-branch" ["infector-plugin.cabal", "library protocol lists infector-plugin:ghc-api"]
            , RejectedCase "plugin-fast-suite-lists-two-libraries-in-one-entry" ["infector-plugin.cabal", "test-suite infector-plugin-test lists infector-plugin:ghc-api"]
            , RejectedCase "plugin-fast-suite-lists-public-library" ["infector-plugin.cabal", "test-suite infector-plugin-test lists infector-plugin"]
            , RejectedCase "tool-suite-lists-plugin" ["infector.cabal", "test-suite infector-test lists infector-plugin"]
            , RejectedCase "tool-end-to-end-suite-lists-ghc-api" ["infector.cabal", "test-suite infector-e2e lists infector-plugin:ghc-api"]
            , RejectedCase "tool-benchmark-lists-plugin" ["infector.cabal", "benchmark infector-bench lists infector-plugin"]
            , RejectedCase "plugin-executable-named-ghc-api-lists-ghc" ["infector-plugin.cabal", "executable ghc-api lists ghc"]
            , RejectedCase "plugin-benchmark-named-compile-suite-lists-ghc-and-plugin" ["infector-plugin.cabal", "benchmark infector-plugin-compile-test lists ghc"]
            , RejectedCase "tool-benchmark-named-end-to-end-suite-lists-plugin" ["infector.cabal", "benchmark infector-e2e lists infector-plugin"]
            , RejectedCase "tool-executable-named-like-a-suite-lists-plugin-protocol" ["infector.cabal", "executable infector-test lists infector-plugin:protocol"]
            ]
        , acceptedCases =
            "plugin-ghc-only-where-allowed"
                :| ["tool-plugin-only-in-end-to-end-suite", "tool-suite-and-benchmark-list-plugin-protocol", "tool-suite-lists-another-plugin-library"]
        , uncoveredFile = plainNotes
        , requiredTool = Nothing
        }

{- | The rule about the project's package descriptions leaves build output and hidden directories out, at any depth, beside the fixture roots.
Git ignores every directory named @dist-newstyle@ or @dist-infector@, so these cases write such directories into a copy of an accepted fixture.
A hidden directory, one whose name starts with a dot, holds the copies of tools such as @.git@ and @.stack-work@, which cabal never takes as packages.
-}
buildOutputTests :: TestTree
buildOutputTests =
    testGroup
        "build output and hidden directories"
        [ testCase "exempts a path below a fixture root or inside build output at any depth, and nothing else" $
            map
                outsidePackageRule
                [ "policy/fixtures/scoreboard/scoreboard.cabal"
                , "dist-newstyle/src/vendor/vendor.cabal"
                , "infector/dist-infector/build/stray/stray.cabal"
                , "./dist-newstyle/stray.cabal"
                , "tools/scoreboard-tools.cabal"
                , "dist-newstyle-notes/stray.cabal"
                ]
                @?= [True, True, True, True, False, False]
        , testCase "exempts a path inside a hidden directory at any depth, while the current directory's dot stays no hidden directory" $
            map
                outsidePackageRule
                [ ".git/modules/vendor/vendor.cabal"
                , "infector/.stack-work/downloaded/stray/stray.cabal"
                , ".warm-build/build/stray/stray.cabal"
                , "./tools/scoreboard-tools.cabal"
                , "tools.d/scoreboard-tools.cabal"
                ]
                @?= [True, True, True, False, False]
        , testCase "looks at the directories of a path alone, and takes neither . nor .. for a hidden directory" $
            map outsidePackageRule [".hidden.cabal", "tools/.tools.cabal", "../sibling/sibling.cabal", "tools/../tools/tools.cabal", "tools/./tools.cabal"]
                @?= replicate 5 False
        , testCase "accepts a project whose build output holds package descriptions with test suites" $
            acceptsStrayDescriptions [["dist-newstyle", "src", "vendor"], ["infector", "dist-infector", "build", "stray"]]
        , testCase "accepts a project whose hidden directories hold package descriptions with test suites" $
            acceptsStrayDescriptions [[".stack-work", "downloaded", "vendor"], ["infector", ".cache", "stray"]]
        , testCase "follows an import through a symbolic link, as cabal 3.16 does, and accepts its harmless target" $ do
            verdict <- linkedImport "program-options\n  ghc-options: -Werror\n"
            verdict @?= Accepted
        , testCase "refuses the field packages in the target of an import through a symbolic link, naming the imported file" $
            linkedImport "packages: tools\n" >>= assertFindings ["cabal/warnings.project", "packages"]
        ]
  where
    -- The verdict on a copy of an accepted fixture whose import cabal/warnings.project is a symbolic link to a file with this content.
    linkedImport :: Text -> IO Verdict
    linkedImport content = withScratch $ \scratch -> do
        environment <- locateEnvironment
        accepted <- fixture environment listedTestSuites AcceptedFixture "every-suite-in-one-list"
        let project = scratch </> "project"
            imported = project </> "cabal" </> "warnings.project"
        copyTree accepted project
        Text.writeFile (project </> "cabal" </> "target.project") content
        removeFile imported
        createFileLink "target.project" imported
        runGate environment listedTestSuites [Target project]

    -- A copy of an accepted fixture with a description that holds a test suite in each of these directories, which the gate must accept.
    acceptsStrayDescriptions :: [[FilePath]] -> IO ()
    acceptsStrayDescriptions directories = withScratch $ \scratch -> do
        environment <- locateEnvironment
        accepted <- fixture environment listedTestSuites AcceptedFixture "every-suite-in-one-list"
        let project = scratch </> "project"
            stray :: Text -> Text
            stray name = Text.unlines ["cabal-version: 3.12", "name: " <> name, "version: 0", "", "test-suite " <> name <> "-test", "  type: exitcode-stdio-1.0", "  main-is: Main.hs"]
        copyTree accepted project
        for_ directories $ \parts -> do
            let directory = foldl (</>) project parts
                name = last ("stray" : parts)
            createDirectoryIfMissing True directory
            Text.writeFile (directory </> name <> ".cabal") (stray (Text.pack name))
        verdict <- runGate environment listedTestSuites [Target project]
        verdict @?= Accepted

{- | Each fixture is a project with the repository's three packages, which the gate judges by the repository's two lists.
The accepted ones hold exactly the listed suites, with a fourth package that has no test suite, a description below a fixture root, or imports.
Their imports include a nested one and two cycles, one of them through the parent directory, and each fixture imports its own @cabal/warnings.project@, which holds no package.
A deadline of 30 seconds turns an adapter that follows a cycle forever into a failure instead of a hang.
Each refused one has one defect, and its diagnostic must name the project file, the description, directory, or imported file, and the target or entry.
-}
listedTestSuitesCases :: FileGateCases
listedTestSuitesCases =
    FileGateCases
        { rejectedCases =
            [ RejectedCase "suite-in-neither-list" ["cabal.project", "infector.cabal", "infector:test:infector-forgotten-test"]
            , RejectedCase "listed-suite-missing" ["cabal.project", "infector:test:infector-contract-test"]
            , RejectedCase "listed-package-missing" ["cabal.project", "infector-policy:test:gates", "infector-policy:test:gates-e2e"]
            , RejectedCase "suite-name-in-another-package" ["cabal.project", "infector-plugin.cabal", "infector-plugin:test:infector-test"]
            , RejectedCase "unreadable-description" ["cabal.project", "infector.cabal", "Cabal-syntax"]
            , RejectedCase "package-directory-without-description" ["cabal.project", "extras"]
            , RejectedCase "glob-in-packages" ["cabal.project", "*/"]
            , RejectedCase "optional-packages" ["cabal.project", "optional-packages"]
            , RejectedCase "packages-in-a-conditional" ["cabal.project", "conditional"]
            , RejectedCase "imported-packages-field" ["cabal.project", "cabal/extra.project", "packages"]
            , RejectedCase "nested-import-optional-packages" ["cabal.project", "cabal/vendor.project", "optional-packages"]
            , RejectedCase "remote-import" ["cabal.project", "https://example.org/scoreboard/shared.project"]
            , RejectedCase "missing-import" ["cabal.project", "cabal/gone.project"]
            , RejectedCase "description-outside-the-packages" ["cabal.project", "tools/scoreboard-tools.cabal"]
            ]
        , acceptedCases = "every-suite-in-one-list" :| ["package-without-test-suite", "description-below-a-fixture-root", "nested-imports", "import-cycle", "import-cycle-through-the-parent"]
        , uncoveredFile = plainNotes
        , requiredTool = Nothing
        }

workflowSyntaxCases :: FileGateCases
workflowSyntaxCases =
    FileGateCases
        { rejectedCases =
            [ RejectedCase "undefined-context-property" ["branch-report.yml", "head_reference"]
            , RejectedCase "runner-label-typo" ["branch-report.yaml", "ubuntu-24.4"]
            ]
        , acceptedCases = "valid-workflow" :| []
        , uncoveredFile = plainNotes
        , requiredTool = Just (Executable "actionlint")
        }

workflowSecurityCases :: FileGateCases
workflowSecurityCases =
    FileGateCases
        { rejectedCases =
            [ RejectedCase "tag-pinned-action" ["toolchain.yml", "unpinned-uses"]
            , RejectedCase "pull-request-target-head-checkout" ["toolchain.yaml", "dangerous-triggers"]
            ]
        , acceptedCases = "pinned-least-privilege" :| []
        , uncoveredFile = plainNotes
        , requiredTool = Just (Executable "zizmor")
        }

{- | The rejecting fixtures hold one HLint configuration each.
Each refusal must name the advisory and the missing restriction, or the line of the one defect, beside the file.
-}
guardedIgnoresCases :: FileGateCases
guardedIgnoresCases =
    FileGateCases
        { rejectedCases =
            [ RejectedCase "missing-guard" [".hlint.yaml", "HSEC-2023-0007", "readFloat"]
            , RejectedCase "commented-guard" [".hlint.yaml", "HSEC-2023-0007", "Text.Read.Lex"]
            , RejectedCase "second-entry-without-within" [".hlint.yaml", "line 12"]
            , RejectedCase "second-entry-with-exceptions" [".hlint.yaml", "line 13"]
            , RejectedCase "ignore-item" [".hlint.yaml", "line 11"]
            , RejectedCase "arguments-item" [".hlint.yaml", "line 11"]
            , RejectedCase "severity-item" [".hlint.yaml", "line 11"]
            , RejectedCase "flow-map-guard" [".hlint.yaml", "line 8"]
            , RejectedCase "shifted-within" [".hlint.yaml", "line 10"]
            , RejectedCase "repeated-within" [".hlint.yaml", "line 10"]
            , RejectedCase "continued-message" [".hlint.yaml", "line 11"]
            , RejectedCase "quoted-name" [".hlint.yaml", "line 4"]
            , RejectedCase "anchor" [".hlint.yaml", "line 5"]
            , RejectedCase "alias" [".hlint.yaml", "line 9"]
            , RejectedCase "tag" [".hlint.yaml", "line 5"]
            , RejectedCase "document-start" [".hlint.yaml", "line 1"]
            , RejectedCase "document-end" [".hlint.yaml", "line 11"]
            , RejectedCase "block-scalar-message" [".hlint.yaml", "line 6"]
            , RejectedCase "quoted-message" [".hlint.yaml", "line 6"]
            , RejectedCase "trailing-comment" [".hlint.yaml", "line 5"]
            , RejectedCase "spaced-empty-list" [".hlint.yaml", "line 5"]
            , RejectedCase "trailing-spaces" [".hlint.yaml", "line 5"]
            , RejectedCase "key-case" [".hlint.yaml", "line 5"]
            , RejectedCase "core-purity-with-a-tab" ["core-purity.yaml", "line 3"]
            , RejectedCase "item-without-entry" [".hlint.yaml", "line 7"]
            , RejectedCase "item-without-entry-at-end" [".hlint.yaml", "line 11"]
            , RejectedCase "key-before-entry" [".hlint.yaml", "line 2"]
            , RejectedCase "names-after-inline-list" [".hlint.yaml", "line 9"]
            , RejectedCase "names-after-key" [".hlint.yaml", "line 6"]
            , RejectedCase "second-message" [".hlint.yaml", "line 7"]
            , RejectedCase "empty-inline-list" [".hlint.yaml", "line 7"]
            , RejectedCase "comment-with-trailing-space" [".hlint.yaml", "line 1"]
            , RejectedCase "message-with-colon-and-space" [".hlint.yaml", "line 6"]
            , RejectedCase "message-with-space-and-hash" [".hlint.yaml", "line 6"]
            , RejectedCase "message-with-trailing-space" [".hlint.yaml", "line 6"]
            , RejectedCase "within-without-space" [".hlint.yaml", "line 5"]
            , RejectedCase "name-without-space" [".hlint.yaml", "line 8"]
            , RejectedCase "padded-inline-list" [".hlint.yaml", "line 8"]
            , RejectedCase "entry-without-names" [".hlint.yaml", "line 2"]
            , RejectedCase "function-name-shape" [".hlint.yaml", "line 4"]
            , RejectedCase "module-name-shape" [".hlint.yaml", "line 8"]
            , RejectedCase "trailing-space-after-names" [".hlint.yaml", "line 8"]
            , RejectedCase "trailing-space-after-item" [".hlint.yaml", "line 7"]
            , RejectedCase "name-without-dash-space" [".hlint.yaml", "line 4"]
            , RejectedCase "indented-comment" [".hlint.yaml", "line 7"]
            ]
        , acceptedCases = "guarded-ignore" :| ["inline-guards", "core-purity-configuration", "comments-among-names"]
        , uncoveredFile = plainNotes
        , requiredTool = Nothing
        }

-- | Refusals of the warnings gate that need no build; the e2e suite runs the builds.
warningsRefusalTests :: TestTree
warningsRefusalTests =
    testGroup
        "warnings"
        [ testCase "rejects a target without a cabal project as empty coverage" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            package <- fixture environment warnings AcceptedFixture "annotated"
            copyTree package (scratch </> "annotated")
            verdict <- runGate environment warnings [Target scratch]
            verdict @?= Rejected EmptyCoverage
        , testCase "rejects a target that does not exist" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            package <- fixture environment warnings AcceptedFixture "annotated"
            project <- assembleProject environment RepositoryWarnings package scratch
            let absent = Target (scratch </> "absent")
            verdict <- runGate environment warnings [absent, Target project]
            verdict @?= Rejected (MissingTarget absent)
        , testCase "rejects as a missing tool when the tool search path lacks cabal" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            package <- fixture environment warnings AcceptedFixture "annotated"
            project <- assembleProject environment RepositoryWarnings package scratch
            let emptyToolDirectory = scratch </> "tools"
            createDirectory emptyToolDirectory
            verdict <- runGate environment{toolSearchPath = [emptyToolDirectory]} warnings [Target project]
            verdict @?= Rejected (MissingTool (Executable "cabal"))
        ]
