{-# LANGUAGE OverloadedStrings #-}

module ProofCampaign (proofCampaignTests) where

import BoundaryCampaign (masked, withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.ByteString.Char8 qualified as Bytes
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import FixtureTree (digestTree)
import NativeReport (Mutant (mutantId, mutantOperator, mutantRuns, mutantSpan, mutantStatus), MutantStatus (Equivalent, Ignored, Killed, NotActivated, NotReached), SourceSpan (spanStartColumn, spanStartLine))
import System.Directory (createDirectory, doesFileExist)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeDirectory, takeFileName, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, testCase, (@?=))

proofCampaignTests :: TestTree
proofCampaignTests =
    testGroup
        "Boolean campaign"
        [ testCase "uses an earlier equality guard and a multivariate integer boundary" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "pure ()"
                Bytes.writeFile (project </> "src/Eligibility.hs") $
                    Bytes.unlines
                        [ "module Eligibility where"
                        , "choose :: Int -> Int -> Int"
                        , "choose x y | x == y = 0"
                        , "           | x < y = 1"
                        , "           | otherwise = 2"
                        , "oddBoundary :: Integer -> Integer -> Bool"
                        , "oddBoundary x y = x + x < y + y + 1"
                        , "ordered :: Word -> Word -> Bool"
                        , "ordered x y = case compare x y of"
                        , "    LT -> x < y"
                        , "    EQ -> False"
                        , "    GT -> False"
                        , "letters :: Char -> Char -> Bool"
                        , "letters x y = x /= y && x < y"
                        , "eitherOrder :: Int -> Int -> Bool"
                        , "eitherOrder x y = x == y || x < y"
                        , "intLiteral :: Int -> Bool"
                        , "intLiteral x = x /= 0 && x < 0"
                        , "wordLiteral :: Word -> Bool"
                        , "wordLiteral x = x == 1 || x < 1"
                        ]
                (discovery, mutants) <- run []
                let ids = [mutantId m | m <- mutants, mutantOperator m == "comparison-boundary", spanStartLine (mutantSpan m) `elem` [4, 7, 10, 14, 16, 18, 20]]
                assertEqual (describeRun discovery) 7 (length ids)
                Bytes.writeFile counter ""
                mapM_
                    ( \key -> do
                        (result, selected) <- run ["--mutant", Text.unpack key]
                        assertEqual (describeRun result) [Equivalent] (map mutantStatus selected)
                        assertBaseline project "not-run"
                    )
                    ids
                Bytes.readFile counter >>= (@?= "")
        , testCase "groups equal comparisons after selection and counts only measured processes" $
            withEligibility $ \project run -> do
                let source = Bytes.unlines ["module Eligibility where", "choose :: Integer -> Int", "choose x = if x == 0 then 1 else 2"]
                    install = Bytes.writeFile (project </> "src/Eligibility.hs") source
                counter <- countingSuite project "unless (choose 65 == 2) exitFailure"
                install
                (discovery, mutants) <- run []
                let ids = sort (map mutantId mutants)
                assertEqual (describeRun discovery) [Killed, Killed] (map mutantStatus mutants)
                case ids of
                    [first, second] -> do
                        _ <- countingSuite project ("unless (choose 65 == 2 || active == Just " <> show (Text.unpack second) <> ") exitFailure")
                        install
                        Bytes.writeFile counter ""
                        let stryker = project </> "stryker.json"
                        (grouped, results) <- run ["--group-duplicates", "--report", "stryker=" <> stryker]
                        assertEqual (describeRun grouped) ExitSuccess (runExitCode grouped)
                        let site identifier = Text.unwords ["src/Eligibility.hs:" <> Text.pack (show (spanStartLine place)) <> ":" <> Text.pack (show (spanStartColumn place)) <> " " <> identifier | m <- results, mutantId m == identifier, let place = mutantSpan m]
                            measured = filter (Text.isPrefixOf "infector: [") (Text.lines (runStandardError grouped))
                        -- The duplicate has no run, so its line follows the killed mutant's at once, with no time.
                        (map masked (take 1 measured), drop 1 measured) @?= (["infector: [1/2] killed " <> site first <> " T s"], ["infector: [2/2] duplicate " <> site second <> " 0.0 s"])
                        [(mutantId m, mutantRuns m) | m <- results, mutantId m == first] @?= [(first, Map.singleton "eligibility:test:ages" Killed)]
                        [mutantRuns m | m <- results, mutantId m == second] @?= [Map.empty]
                        readFile counter >>= (@?= ["baseline", "baseline", Text.unpack first]) . lines
                        bytes <- Bytes.readFile (takeDirectory project </> "report.json")
                        mapM_ (\field -> assertBool (Bytes.unpack bytes) (field `Bytes.isInfixOf` bytes)) ["\"format-number\": 3", "\"status\": \"duplicate\"", "\"duplicate-of\": \"" <> Bytes.pack (Text.unpack first) <> "\"", "\"denominator\": 1"]
                        Bytes.writeFile counter ""
                        exported <- Bytes.readFile stryker
                        assertBool (Bytes.unpack exported) (("\"statusReason\": \"Duplicate of " <> Bytes.pack (Text.unpack first) <> "\"") `Bytes.isInfixOf` exported)
                        -- The journal decides the representative, which stands for its duplicate again without a run of either.
                        (again, rerun) <- run ["--group-duplicates", "--report", "stryker=" <> stryker]
                        assertEqual (describeRun again) ExitSuccess (runExitCode again)
                        filter (\line -> any (`Text.isPrefixOf` line) ["infector: the ", "infector: these", "infector: ["]) (Text.lines (runStandardError again))
                            @?= ["infector: the journal decides 1 of the 2 mutants to measure", "infector: [2/2] duplicate " <> site second <> " 0.0 s"]
                        [(mutantId m, mutantStatus m, mutantRuns m) | m <- rerun] @?= [(mutantId m, mutantStatus m, mutantRuns m) | m <- results]
                        readFile counter >>= (@?= ["baseline", "baseline"]) . lines
                        Bytes.readFile (takeDirectory project </> "report.json") >>= (@?= bytes)
                        Bytes.readFile stryker >>= (@?= exported)
                        Bytes.writeFile counter ""
                        (single, selected) <- run ["--group-duplicates", "--mutant", Text.unpack second]
                        assertEqual (describeRun single) (ExitFailure 1) (runExitCode single)
                        [(mutantId m, Map.size (mutantRuns m)) | m <- selected] @?= [(second, 1)]
                        readFile counter >>= (@?= ["baseline", "baseline", Text.unpack second]) . lines
                        _ <- countingSuite project ("if active == Just " <> show (Text.unpack first) <> " then pure () else unless (choose 65 == 2) exitFailure")
                        install
                        Bytes.writeFile counter ""
                        (_, inconclusive) <- run ["--group-duplicates"]
                        sort [(mutantId m, mutantStatus m) | m <- inconclusive] @?= [(first, NotActivated), (second, Killed)]
                        readFile counter >>= (@?= ["baseline", "baseline", Text.unpack first, Text.unpack second]) . lines
                    _ -> fail "expected two selected comparisons"
        , testCase "requires disabled rewrite rules throughout a consuming build" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "pure ()"
                Bytes.appendFile (project </> "src/Eligibility.hs") "{-# NOINLINE same #-}\n{-# RULES \"observe\" forall p. same p = False #-}\n"
                writeFile (project </> "cabal.project.local") "package *\n  ghc-options: -fno-enable-rewrite-rules\n"
                (safe, selected) <- run ["--mutant=664ee28747796908"]
                assertEqual (describeRun safe) [Equivalent] (map mutantStatus selected)
                doesFileExist counter >>= (@?= False)
                let client = project </> "test/Main.hs"
                body <- Bytes.readFile client
                Bytes.writeFile client ("{-# OPTIONS_GHC -fenable-rewrite-rules #-}\n" <> body)
                (unsafe, measured) <- run ["--mutant=664ee28747796908"]
                assertEqual (describeRun unsafe) [NotReached] (map mutantStatus measured)
                readFile counter >>= (@?= ["baseline", "baseline"]) . lines
        , testCase "skips unreachable and affine edits in the installed CLI" $
            withEligibility $ \project run -> do
                let source =
                        Bytes.unlines
                            [ "module Eligibility where"
                            , "offset :: Integer -> Integer"
                            , "offset x = x + 0"
                            , "boundary :: Integer -> Bool"
                            , "boundary x = x + x < 1"
                            , "hidden :: Bool -> Int -> Int"
                            , "hidden p x = if p then x else if p then x + 1 else x"
                            , "hiddenCase :: Bool -> Int -> Int"
                            , "hiddenCase p x = case p of { True -> x; False -> case p of { True -> x + 1; False -> x } }"
                            , "signed :: Double -> Double"
                            , "signed x = x + 0"
                            , "crosses :: Integer -> Bool"
                            , "crosses x = x < 0"
                            ]
                    install = Bytes.writeFile (project </> "src/Eligibility.hs") source
                counter <- countingSuite project "pure ()"
                install
                (discovery, mutants) <- run []
                let matching line op = [m | m <- mutants, spanStartLine (mutantSpan m) == line, mutantOperator m == op]
                    proven = concat [matching 3 "arithmetic-operator", matching 5 "comparison-boundary", matching 7 "arithmetic-operator", matching 9 "arithmetic-operator"]
                    measured = matching 11 "arithmetic-operator" <> matching 13 "comparison-boundary"
                assertEqual (describeRun discovery) 4 (length proven)
                assertEqual "distinct signed-zero and boundary controls" 2 (length measured)
                map mutantStatus measured @?= replicate 2 NotReached
                _ <- countingSuite project "exitFailure"
                install
                Bytes.writeFile counter ""
                mapM_
                    ( \m -> do
                        (result, selected) <- run ["--mutant", Text.unpack (mutantId m)]
                        assertEqual (describeRun result) (ExitSuccess, [(Equivalent, Map.empty)]) (runExitCode result, [(mutantStatus s, mutantRuns s) | s <- selected])
                        assertBaseline project "not-run"
                    )
                    proven
                Bytes.readFile counter >>= (@?= "")
        , testCase "replays a proven mutant without starting a failing suite" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                (result, mutants) <- run ["--mutant=664ee28747796908"]
                launched <- doesFileExist counter
                assertEqual (describeRun result) (ExitSuccess, False, [(Equivalent, Map.empty)]) (runExitCode result, launched, [(mutantStatus m, mutantRuns m) | m <- mutants])
                assertBaseline project "not-run"
        , testCase "runs no suite when a proof and an ignore directive cover every edit" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                Bytes.writeFile (project </> "src/Eligibility.hs") $
                    Bytes.unlines
                        [ "module Eligibility where"
                        , "same :: Bool -> Bool"
                        , "-- infector:ignore-next [condition-negation] Keep the connective under test."
                        , "same p = p && p"
                        ]
                (result, mutants) <- run ["--group-duplicates", "--jobs=2"]
                assertEqual (describeRun result) ExitSuccess (runExitCode result)
                [(mutantOperator m, mutantStatus m) | m <- mutants] @?= [("condition-negation", Ignored), ("boolean-connective", Equivalent), ("condition-negation", Ignored)]
                assertBool (describeRun result) (all (Map.null . mutantRuns) mutants)
                doesFileExist counter >>= (@?= False)
                assertBaseline project "not-run"
        , testCase "counts actual baseline and mutant launches for a mixed selection" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "unless (same True && not (same False)) exitFailure"
                (result, mutants) <- run ["--mutate-package=eligibility"]
                assertEqual (describeRun result) ExitSuccess (runExitCode result)
                [mutantId m | m <- mutants, mutantStatus m == Equivalent, Map.null (mutantRuns m)] @?= ["664ee28747796908"]
                let measured = [Text.unpack (mutantId m) | m <- mutants, mutantStatus m == Killed, mutantRuns m == Map.singleton "eligibility:test:ages" Killed]
                length measured @?= 2
                length mutants @?= 3
                launches <- lines <$> readFile counter
                sort launches @?= sort (["baseline", "baseline"] <> measured)
                assertBaseline project "passed"
        , testCase "completes an empty package selection without starting a failing suite" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility where\nsame :: a -> a\nsame p = p\n"
                (result, mutants) <- run ["--mutate-package=eligibility"]
                assertEqual (describeRun result) (ExitSuccess, []) (runExitCode result, mutants)
                assertBool (describeRun result) ("0 mutants selected" `Text.isInfixOf` runStandardError result)
                doesFileExist counter >>= (@?= False)
                assertBaseline project "not-run"
        , testCase "rejects an absent replay ID before launching a suite" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                (result, mutants) <- run ["--mutant=0000000000000000"]
                assertEqual (describeRun result) (ExitFailure 64, []) (runExitCode result, mutants)
                assertBool (describeRun result) ("0000000000000000 is absent" `Text.isInfixOf` runStandardError result)
                doesFileExist counter >>= (@?= False)
        , testCase "requires a proof or an ignore directive from a suite compiling its own copy of the module" $
            withEligibility $ \project run -> do
                counter <- countingSuite project "exitFailure"
                let specs = project </> "specs"
                createDirectory specs
                writeFile (specs </> "specs.cabal") $
                    unlines
                        [ "cabal-version: 3.0"
                        , "name: specs"
                        , "version: 1"
                        , "test-suite copy"
                        , "  type: exitcode-stdio-1.0"
                        , "  main-is: Main.hs"
                        , "  hs-source-dirs: ../test ../src"
                        , "  other-modules: Eligibility"
                        , "  build-depends: base"
                        , "  default-language: Haskell2010"
                        ]
                writeFile (project </> "cabal.project") "packages: . specs\nactive-repositories: :none\n"
                writeFile (project </> "cabal.project.local") "package specs\n  ghc-options: -fclear-plugins\n"
                (result, _) <- run ["--mutant=664ee28747796908"]
                outputs <- map takeFileName . Map.keys <$> digestTree [] (project </> "dist-infector/build")
                assertEqual "two compiled copies, one manifest" [2, 1] [length (filter (== name) outputs) | name <- ["Eligibility.hi", "Eligibility.hi.infector.json"]]
                assertEqual (describeRun result) (ExitFailure 3) (runExitCode result)
                launches <- lines <$> readFile counter
                launches @?= ["baseline"]
                Bytes.writeFile counter ""
                Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility where\n-- infector:ignore-binding Check agreement across copies.\nsame :: Bool -> Bool\nsame p = p && p\n"
                (unconfirmed, _) <- run []
                assertEqual (describeRun unconfirmed) (ExitFailure 3) (runExitCode unconfirmed)
                readFile counter >>= (@?= ["baseline"]) . lines
        ]

assertBaseline :: FilePath -> Bytes.ByteString -> Assertion
assertBaseline project expected = do
    report <- Bytes.readFile (takeDirectory project </> "report.json")
    assertBool (Bytes.unpack report) (("\"baseline\": \"" <> expected <> "\"") `Bytes.isInfixOf` report)

countingSuite :: FilePath -> String -> IO FilePath
countingSuite project assertion = do
    let counter = project </> "suite-launches"
    Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility where\nsame :: Bool -> Bool\nsame p = p && p\n"
    writeFile
        (project </> "test/Main.hs")
        ( unlines
            [ "module Main where"
            , "import Control.Monad (unless)"
            , "import Eligibility"
            , "import System.Environment (lookupEnv)"
            , "import System.Exit (exitFailure)"
            , "main :: IO ()"
            , "main = do"
            , "  active <- lookupEnv \"INFECTOR_ACTIVE\""
            , "  appendFile " <> show counter <> " (maybe \"baseline\" id active ++ \"\\n\")"
            , "  " <> assertion
            ]
        )
    pure counter
