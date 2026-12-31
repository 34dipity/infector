{-# LANGUAGE OverloadedStrings #-}

module ProjectCampaign (projectTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun, runCaptured)
import Data.ByteString.Char8 qualified as Bytes
import Data.List (isPrefixOf, nub)
import Data.Maybe (fromMaybe)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import FixtureTree (copyFixture, writeHackageProject)
import NativeReport (Mutant (mutantId, mutantOriginal, mutantReplacement, mutantStatus), MutantStatus (Killed, Survived, Timeout), Report (reportFiles, reportSuites), ReportedFile (reportedMutants, reportedPath), SuiteRecord (suiteId), readReport)
import PluginBuild (PluginBuild (pluginPackageDb, pluginUnitId), locatePluginBuild)
import System.Directory (copyFile, createDirectory, createDirectoryLink, createFileLink, doesDirectoryExist, doesFileExist, findExecutable, makeAbsolute, removeFile, renameDirectory, renameFile)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeDirectory, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)

projectTests :: TestTree
projectTests =
    testGroup
        "Cabal test suites"
        [ testCase "loads the registered plugin when a project defines Infector.Plugin" $
            withEligibility $ \project run -> do
                definePluginModule project
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus mutants)
        , testCase "reads interfaces with the compiler selected by Cabal" $
            checkProjectTools (const (pure ()))
        , testCase "loads a shadowed plugin with the toolchain selected by Cabal" $
            checkProjectTools definePluginModule
        , testCase "links the project's library when it shares the plugin's Cabal unit ID" $
            checkLocalUnit "infector-plugin" (const (pure ()))
        , testCase "links the project's library when it shares the plugin's Cabal unit ID and module" $
            checkLocalUnit "infector-plugin" definePluginModule
        , testCase "keeps other units from the plugin database out of the project's dependencies" $
            checkLocalUnit "infector" (const (pure ()))
        , testCase "loads a shadowed plugin from a cache path containing a semicolon" $
            withEligibility $ \project _ -> do
                definePluginModule project
                let scratch = takeDirectory project
                    report = scratch </> "cached.json"
                inherited <- getEnvironment
                let environment = ("XDG_CACHE_HOME", scratch </> "cache;plugins") : filter (\(key, _) -> key /= "XDG_CACHE_HOME" && not ("INFECTOR_" `isPrefixOf` key)) inherited
                result <- runCaptured project "infector" ["run", "--report", "json=" <> report] environment
                assertEqual (describeRun result) (ExitFailure 1) (runExitCode result)
                parsed <- readReport report >>= either assertFailure pure
                assertEqual "mutation verdicts" [Survived, Killed] (map mutantStatus (concatMap reportedMutants (reportFiles parsed)))
        , testCase "honors a package that clears plugins when it defines Infector.Plugin" $
            withEligibility $ \project run -> do
                definePluginModule project
                writeFile (project </> "cabal.project.local") "package eligibility\n  ghc-options: -fclear-plugins\n"
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 5, []) (runExitCode result, mutants)
                assertBool (describeRun result) ("src/Infector/Plugin.hs" `Text.isInfixOf` runStandardError result)
        , testCase "ignores cached mutation sites when a Cabal package turns the plugin off" $
            withEligibility $ \project run -> do
                (before, initial) <- run []
                assertEqual (describeRun before) (ExitFailure 1, [Survived, Killed]) (runExitCode before, map mutantStatus initial)
                let configuration = project </> "cabal.project.local"
                writeFile configuration "package eligibility\n  ghc-options: -fclear-plugins\n"
                (cleared, mutants) <- run []
                assertEqual (describeRun cleared) (ExitFailure 5, []) (runExitCode cleared, mutants)
                removeFile configuration
                (after, restored) <- run []
                assertEqual (describeRun after) (runExitCode before, initial) (runExitCode after, restored)
        , testCase "instruments an unchanged module after its Cabal package turns the plugin on" $
            withEligibility $ \project run -> do
                let configuration = project </> "cabal.project.local"
                writeFile configuration "package eligibility\n  ghc-options: -fclear-plugins\n"
                (cleared, initial) <- run []
                assertEqual (describeRun cleared) (ExitFailure 5, []) (runExitCode cleared, initial)
                removeFile configuration
                (restored, mutants) <- run []
                assertEqual (describeRun restored) (ExitFailure 1, [Survived, Killed]) (runExitCode restored, map mutantStatus mutants)
        , testCase "keeps an implicit package inside an unrelated enclosing Cabal project" $
            withEligibility $ \project run -> do
                let parent = takeDirectory project
                copyFixture ("fixtures" </> "e2e" </> "plain") (parent </> "unrelated")
                writeFile (parent </> "cabal.project") "packages: unrelated\nactive-repositories: :none\n"
                removeFile (project </> "cabal.project")
                (result, mutants) <- run ["--mutate-package", "eligibility"]
                assertEqual (describeRun result) (ExitFailure 1, [(">=", Survived), (">=", Killed)]) (runExitCode result, [(mutantOriginal m, mutantStatus m) | m <- mutants])
        , testCase "times out a mutant that outlives its passing baselines" $
            withEligibility $ \project run -> do
                Bytes.writeFile
                    (project </> "test/Main.hs")
                    ( Bytes.unlines
                        ["module Main where", "import Control.Concurrent (threadDelay)", "import Control.Monad (when)", "import Eligibility (eligible)", "import System.Environment (lookupEnv)", "main :: IO ()", "main = do", "  print (eligible 19 18)", "  active <- lookupEnv \"INFECTOR_ACTIVE\"", "  when (active /= Nothing) (threadDelay 8000000)"]
                    )
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 2, [Timeout, Timeout]) (runExitCode result, map mutantStatus mutants)
                mapM_ (\m -> assertBool (describeRun result) (("infector run --mutant " <> mutantId m) `Text.isInfixOf` runStandardError result)) mutants
                let output = Text.lines (runStandardError result)
                assertBool (describeRun result) ("Timed out in: eligibility:test:ages" `elem` output)
                mapM_
                    ( \prefix -> do
                        let paths = [Text.unpack path | line <- output, Just path <- [Text.stripPrefix prefix line]]
                        assertEqual (describeRun result) (length mutants) (length (nub paths))
                        mapM_ (\path -> assertBool path =<< doesFileExist path) paths
                    )
                    ["Test stdout: ", "Test stderr: "]
        , testCase "isolates temporary files and actual HPC coverage for each suite run" $
            withEligibility $ \project run -> do
                Bytes.appendFile (project </> "cabal.project") "package eligibility\n  ghc-options: -fhpc\n"
                Bytes.writeFile
                    (project </> "test/Main.hs")
                    ( Bytes.unlines
                        ["module Main where", "import Eligibility (eligible)", "import System.Environment (lookupEnv)", "main :: IO ()", "main = do", "  tmp <- lookupEnv \"TMPDIR\"", "  tix <- lookupEnv \"HPCTIXFILE\"", "  appendFile \"observed-paths\" (show (tmp, tix) ++ \"\\n\")", "  print (eligible 19 18)"]
                    )
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 1, [Survived, Survived]) (runExitCode result, map mutantStatus mutants)
                observations <- lines <$> readFile (project </> "observed-paths")
                let paths :: [(FilePath, FilePath)]
                    paths = [(tmp, tix) | line <- observations, Just (Just tmp, Just tix) <- [readMaybe line]]
                    inside = isPrefixOf (project </> "dist-infector" <> "/")
                assertEqual "two baselines and two active mutations" 4 (length observations)
                assertEqual "distinct temporary directories" 4 (length (nub (map fst paths)))
                assertEqual "distinct coverage files" 4 (length (nub (map snd paths)))
                mapM_
                    ( \(tmp, tix) -> do
                        assertBool "paths belong to the campaign" (inside tmp && inside tix)
                        assertBool "the temporary directory exists" =<< doesDirectoryExist tmp
                        assertBool "the coverage file exists" =<< doesFileExist tix
                        assertBool "GHC wrote coverage" . Bytes.isPrefixOf "Tix " =<< Bytes.readFile tix
                    )
                    paths
        , testCase "runs a QuickCheck property through Hspec" $
            withEligibility $ \project run -> do
                let package = project </> "eligibility.cabal"
                description <- Bytes.readFile package
                Bytes.writeFile package (Bytes.unlines [if line == "  build-depends: base, eligibility" then line <> ", hspec, QuickCheck" else line | line <- Bytes.lines description])
                writeHackageProject project
                Bytes.writeFile
                    (project </> "test/Main.hs")
                    ( Bytes.unlines
                        ["module Main where", "import Eligibility (eligible)", "import Test.Hspec (hspec)", "import Test.Hspec.QuickCheck (prop)", "import Test.QuickCheck (elements, forAll)", "main :: IO ()", "main = hspec $ prop \"ages around the minimum\" $ forAll (elements [17, 19]) $ \\age -> eligible age 18 == (age >= 18)"]
                    )
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus mutants)
        , testCase "uses only the active comparison when Cabal changes optimization" $
            withEligibility $ \project run -> do
                let configuration = project </> "cabal.project"
                    originalScope :: [(Text.Text, MutantStatus)]
                    originalScope = [("Bounds.>", Survived)]
                    check settings code expected = do
                        Bytes.writeFile configuration (Bytes.unlines (["packages: .", "active-repositories: :none"] <> settings))
                        (result, mutants) <- run []
                        assertEqual (describeRun result) (code, expected) (runExitCode result, [(mutantReplacement m, mutantStatus m) | m <- mutants])
                        pure (map mutantId mutants)
                Bytes.writeFile
                    (project </> "src/Eligibility.hs")
                    (Bytes.unlines ["{-# LANGUAGE CPP #-}", "module Eligibility (eligible) where", "import Prelude", "#ifdef OPPOSITE", "import qualified Prelude as Bounds ((>=), (<))", "#else", "import qualified Prelude as Bounds ((>=), (>))", "#endif", "eligible age limit = age Bounds.>= limit"])
                original <- check [] (ExitFailure 1) originalScope
                _ <- check ["package eligibility", "  optimization: False", "  ghc-options: -DOPPOSITE"] ExitSuccess [("Bounds.<", Killed)]
                restored <- check [] (ExitFailure 1) originalScope
                assertEqual "restored comparison ID" original restored
        , testCase "selects the source directory of the configured Cabal branch" $
            withEligibility $ \project run -> do
                let package = project </> "eligibility.cabal"
                    projectFile = project </> "cabal.project"
                    check directory = do
                        (result, mutants) <- run []
                        assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus mutants)
                        assertBool (describeRun result) ((directory <> "/Eligibility.hs:4:31") `Text.isInfixOf` runStandardError result)
                createDirectory (project </> "alternate")
                copyFile (project </> "src/Eligibility.hs") (project </> "alternate/Eligibility.hs")
                description <- Bytes.readFile package
                let configure :: Bytes.ByteString -> [Bytes.ByteString]
                    configure "library" = ["flag alternate", "  default: False", "  manual: True", "", "library"]
                    configure "  hs-source-dirs: src" = ["  if flag(alternate) && impl(ghc >= 9) && !os(windows)", "    hs-source-dirs: alternate", "  else", "    hs-source-dirs: src"]
                    configure line = [line]
                Bytes.writeFile package (Bytes.unlines (concatMap configure (Bytes.lines description)))
                check "src"
                Bytes.appendFile projectFile "package eligibility\n  flags: +alternate\n"
                check "alternate"
                removeFile projectFile
                check "src"
        , testCase "tests an explicit or implicit project with an executable outside the suite build" $
            withEligibility $ \project run -> do
                let app = project </> "app"
                createDirectory app
                Bytes.writeFile (app </> "Main.hs") "module Main where\nmain :: IO ()\nmain = print ((1 :: Int) + 2)\n"
                Bytes.appendFile (project </> "eligibility.cabal") (Bytes.unlines ["", "executable greet", "  main-is: Main.hs", "  hs-source-dirs: app", "  build-depends: base", "  default-language: Haskell2010"])
                let check = do
                        (result, mutants) <- run []
                        assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus mutants)
                check
                removeFile (project </> "cabal.project")
                check
        , testCase "loads a plugin database relative to the project root in a nested package" $
            checkPluginDirectory "plugin registration"
        , testCase "replays a plugin database whose directory name ends in whitespace" $
            checkPluginDirectory "driver's $db\t\n"
        , testCase "runs shared edits despite traces from a switch missing in another unit" $
            withEligibility $ \project run -> do
                Bytes.writeFile (project </> "src/Eligibility.hs") (Bytes.unlines ["{-# LANGUAGE CPP #-}", "module Eligibility (eligible) where", "eligible :: Int -> Int -> Bool", "eligible age limit = bump age > limit", "bump :: Int -> Int", "#ifdef TEST_COPY", "bump = succ", "#else", "bump n = n + 1", "#endif"])
                (single, initial) <- run []
                partial <- case [mutantId m | m <- initial, mutantOriginal m == "+"] of
                    [identifier] -> pure identifier
                    _ -> assertFailure (describeRun single)
                Bytes.appendFile (project </> "eligibility.cabal") (Bytes.unlines ["", "test-suite copied", "  type: exitcode-stdio-1.0", "  main-is: Main.hs", "  hs-source-dirs: test src", "  other-modules: Eligibility", "  build-depends: base", "  cpp-options: -DTEST_COPY", "  default-language: Haskell2010"])
                (both, shared) <- run []
                assertEqual (describeRun both) (ExitSuccess, [(">", ">=", Killed), (">", "<=", Killed)]) (runExitCode both, [(mutantOriginal m, mutantReplacement m, mutantStatus m) | m <- shared])
                (refused, _) <- run ["--mutant", Text.unpack partial]
                assertEqual (describeRun refused) (ExitFailure 64) (runExitCode refused)
                assertBool (describeRun refused) ("partial-occurrence" `Text.isInfixOf` runStandardError refused && "not instrumented in " `Text.isInfixOf` runStandardError refused)
        , testCase "replays suites in separate packages with their arguments and working directories" $
            withEligibility $ \project run -> do
                let library = project </> "lib"
                createDirectory library
                renameDirectory (project </> "src") (library </> "src")
                renameFile (project </> "eligibility.cabal") (library </> "eligibility.cabal")
                description <- Bytes.readFile (library </> "eligibility.cabal")
                Bytes.writeFile (library </> "eligibility.cabal") (fst (Bytes.breakSubstring "test-suite" description))
                mapM_ (makeSuite project) ["specs", "properties"]
                Bytes.writeFile (project </> "cabal.project") "packages: lib specs properties\nactive-repositories: :none\ntest-options: --age 18\n"
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus mutants)
                mapM_
                    (\name -> assertBool (describeRun result) (Text.isInfixOf name (runStandardError result)))
                    ["specs:test:ages", "properties:test:ages", "lib/src/Eligibility.hs"]
                let specs = project </> "specs"
                    package = specs </> "specs.cabal"
                packageText <- Bytes.readFile package
                Bytes.writeFile package (Bytes.unlines [if line == "  build-depends: base, eligibility" then line <> ", specs" else line | line <- Bytes.lines packageText])
                Bytes.appendFile package "\nlibrary\n  exposed-modules: Helper\n  build-depends: base\n  default-language: Haskell2010\n"
                Bytes.writeFile (specs </> "Helper.hs") "module Helper where\nhelper :: Int -> Int\nhelper n = n + 1\n"
                (_, allSources) <- run []
                assertEqual "three edits across both local libraries" 3 (length allSources)
                (focused, selected) <- run ["--mutate-package", "eligibility", "--report", "json=focused.json"]
                assertEqual (describeRun focused) (map mutantId mutants) (map mutantId selected)
                assertBool (describeRun focused) ("specs:test:ages" `Text.isInfixOf` runStandardError focused)
                let report file = readReport (project </> file) >>= either assertFailure pure
                case filter (Text.isPrefixOf "infector run ") (Text.lines (runStandardError focused)) of
                    [command] -> do
                        inherited <- getEnvironment
                        let cache = project </> "replay-cache"
                            environment = ("XDG_CACHE_HOME", cache) : filter ((/= "XDG_CACHE_HOME") . fst) inherited
                        replayed <- runCaptured project "sh" ["-c", Text.unpack command <> " --report json=replayed.json"] environment
                        assertEqual (describeRun replayed) (runExitCode focused) (runExitCode replayed)
                        assertEqual "replay uses the explicit plugin registration" False =<< doesDirectoryExist (cache </> "infector")
                        before <- report "focused.json"
                        after <- report "replayed.json"
                        assertEqual "replay selects the same source files" (map reportedPath (reportFiles before)) (map reportedPath (reportFiles after))
                        assertEqual "identities, verdicts, and reaching suites" (survivingFiles before) (reportFiles after)
                        assertEqual "local test suites" (map suiteId (reportSuites before)) (map suiteId (reportSuites after))
                    _ -> assertFailure (describeRun focused)
                (narrowed, measured) <- run ["--mutate-package", "eligibility", "--suite", "specs:test:ages", "--report", "json=narrowed.json"]
                assertEqual (describeRun narrowed) (runExitCode focused, map mutantStatus selected) (runExitCode narrowed, map mutantStatus measured)
                suites <- traverse (fmap (map suiteId . reportSuites) . report) ["focused.json", "narrowed.json"]
                assertEqual "the suites of both reports" [["properties:test:ages", "specs:test:ages"], ["specs:test:ages"]] suites
                assertBool (describeRun narrowed) (" --suite 'specs:test:ages' --mutant " `Text.isInfixOf` runStandardError narrowed)
                (missing, _) <- run ["--mutate-package=absent"]
                assertBool (describeRun missing) ("unknown local package: absent" `Text.isInfixOf` runStandardError missing)
        ]

checkLocalUnit :: Text.Text -> (FilePath -> IO ()) -> IO ()
checkLocalUnit packageName prepare = withEligibility $ \project run -> do
    prepare project
    let old = project </> "eligibility.cabal"
    original <- TextIO.readFile old
    TextIO.writeFile (project </> Text.unpack packageName <> ".cabal") (Text.replace "0.1.0.0" "0" (Text.replace "eligibility" packageName original))
    removeFile old
    (result, mutants) <- run []
    assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus mutants)

checkProjectTools :: (FilePath -> IO ()) -> IO ()
checkProjectTools prepare = withEligibility $ \project _ -> do
    prepare project
    let scratch = takeDirectory project
        unrelated = scratch </> "unrelated-tools"
        report = scratch </> "selected-tools.json"
        executable name = findExecutable name >>= maybe (assertFailure ("missing " <> name)) makeAbsolute
    compiler <- executable "ghc"
    packageTool <- executable "ghc-pkg"
    unused <- executable "false"
    createDirectory unrelated
    mapM_ (createFileLink unused . (unrelated </>)) ["ghc", "ghc-pkg"]
    writeFile (project </> "cabal.project.local") (unlines ["with-compiler: " <> compiler, "with-hc-pkg: " <> packageTool])
    inherited <- getEnvironment
    let environment = ("PATH", unrelated <> ":" <> fromMaybe "" (lookup "PATH" inherited)) : filter (\(key, _) -> key /= "PATH" && not ("INFECTOR_" `isPrefixOf` key)) inherited
    result <- runCaptured project "infector" ["run", "--report", "json=" <> report] environment
    assertEqual (describeRun result) (ExitFailure 1) (runExitCode result)
    parsed <- readReport report >>= either assertFailure pure
    assertEqual "mutation verdicts" [Survived, Killed] (map mutantStatus (concatMap reportedMutants (reportFiles parsed)))

definePluginModule :: FilePath -> IO ()
definePluginModule project = do
    let source = project </> "src/Infector/Plugin.hs"
        renameModule path = do
            contents <- TextIO.readFile path
            TextIO.writeFile path (Text.replace "Eligibility" "Infector.Plugin" contents)
    createDirectory (project </> "src/Infector")
    renameFile (project </> "src/Eligibility.hs") source
    mapM_ renameModule [project </> "eligibility.cabal", source, project </> "test/Main.hs"]

checkPluginDirectory :: FilePath -> IO ()
checkPluginDirectory database = withEligibility $ \project _ -> do
    let root = takeDirectory project
        report name = readReport (root </> name) >>= either assertFailure pure
    Bytes.writeFile (root </> "cabal.project") "packages: project\nactive-repositories: :none\n"
    plugin <- locatePluginBuild
    createDirectoryLink (pluginPackageDb plugin) (root </> database)
    environment <- getEnvironment
    original <- runCaptured root "infector" ["run", "--plugin-package-db", database, "--plugin-unit-id", pluginUnitId plugin, "--report", "json=original.json"] environment
    assertEqual (describeRun original) (ExitFailure 1) (runExitCode original)
    let commands = filter (\line -> any (`Text.isPrefixOf` line) ["infector run ", "sh -c "]) (Text.lines (runStandardError original))
    case commands of
        [command] -> do
            replayed <- runCaptured root "sh" ["-c", Text.unpack command <> " --report json=replayed.json"] environment
            assertEqual (describeRun replayed) (runExitCode original) (runExitCode replayed)
            before <- report "original.json"
            after <- report "replayed.json"
            assertEqual "nested library source" ["project/src/Eligibility.hs"] (map reportedPath (reportFiles before))
            assertEqual "replayed mutations" (survivingFiles before) (reportFiles after)
        _ -> assertFailure (describeRun original)

survivingFiles :: Report -> [ReportedFile]
survivingFiles report = [file{reportedMutants = filter ((== Survived) . mutantStatus) (reportedMutants file)} | file <- reportFiles report]

makeSuite :: FilePath -> String -> IO ()
makeSuite project name = do
    let directory = project </> name
    createDirectory directory
    Bytes.writeFile
        (directory </> name <> ".cabal")
        ( Bytes.unlines
            ["cabal-version: 3.0", "name: " <> Bytes.pack name, "version: 0.1", "test-suite ages", "  type: exitcode-stdio-1.0", "  main-is: Main.hs", "  build-depends: base, eligibility", "  default-language: Haskell2010"]
        )
    writeFile (directory </> "token") name
    Bytes.writeFile
        (directory </> "Main.hs")
        ( Bytes.unlines
            ["module Main where", "import Eligibility (eligible)", "import Control.Monad (unless)", "import System.Environment (getArgs, getEnv)", "import System.Exit (exitFailure)", "main :: IO ()", "main = do", "  args <- getArgs", "  cwdMarker <- readFile \"token\"", "  path <- getEnv \"PATH\"", "  unless (args == [\"--age\", \"18\"] && cwdMarker == " <> Bytes.pack (show name) <> " && not (null path) && eligible 19 18) exitFailure"]
        )
