{-# LANGUAGE OverloadedStrings #-}

module BoundaryCampaign (boundaryTests, withEligibility, masked) where

import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun, runCaptured)
import Control.Monad (when)
import Data.ByteString.Char8 qualified as Bytes
import Data.Char (isDigit)
import Data.List (intercalate, isInfixOf, isPrefixOf, partition, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust)
import Data.Text qualified as Text
import Data.Text.IO qualified as TextIO
import FixtureTree (copyFixture, writeHackageProject)
import NativeReport (Mutant (mutantId, mutantOperator, mutantOriginal, mutantReplacement, mutantRuns, mutantStatus), MutantStatus (Equivalent, Killed, NotReached, Survived), Report (reportFiles), ReportedFile (reportedMutants), readReport)
import PluginBuild (PluginBuild (pluginPackageDb, pluginUnitId), locatePluginBuild)
import System.Directory (canonicalizePath, createDirectory, doesFileExist, findExecutable, makeAbsolute, removeFile, renameDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))

boundaryTests :: TestTree
boundaryTests =
    testGroup
        "age boundary"
        [ testCase "replays each comparison independently when only the inclusive boundary survives" $
            withEligibility $ \project run -> do
                let source = project </> "src/Eligibility.hs"
                definitions <- TextIO.readFile source
                TextIO.writeFile source (Text.replace "module Eligibility (eligible) where" "module Eligibility where" definitions)
                Bytes.appendFile source "\nsame :: Char -> Char -> Bool\nsame x y = x == y\n\ndifferent :: Char -> Char -> Bool\ndifferent = (Prelude./=)\n"
                Bytes.writeFile (project </> "test/Main.hs") (Bytes.unlines ["module Main where", "import Control.Monad (unless)", "import System.Exit (exitFailure)", "import Eligibility", "main = unless (and [not (eligible 17 18), eligible 19 18, same 'x' 'x', different 'x' 'y']) exitFailure"])
                (result, mutants) <- run []
                assertEqual (describeRun result) (ExitFailure 1) (runExitCode result)
                assertEqual
                    "replacement and status"
                    [ ("comparison-boundary", ">=", ">", Survived)
                    , ("comparison-negation", ">=", "<", Killed)
                    , ("comparison-negation", "==", "/=", Killed)
                    , ("comparison-negation", "(Prelude./=)", "(Prelude.==)", Killed)
                    ]
                    [(mutantOperator mutant, mutantOriginal mutant, mutantReplacement mutant, mutantStatus mutant) | mutant <- mutants]
                boundary <- boundaryId mutants
                boundary @?= "3675ea67442a428a"
                mapM_
                    ( \mutant -> do
                        (replay, selected) <- run ["--mutant", Text.unpack (mutantId mutant)]
                        assertEqual (describeRun replay) [mutant] selected
                        mutantRuns mutant @?= Map.singleton "eligibility:test:ages" (mutantStatus mutant)
                    )
                    (take 2 mutants)
        , testCase "replays a surviving choose condition after testing distinct branches" $
            withEligibility $ \project run -> do
                let tests = project </> "test/Main.hs"
                    law = Bytes.unlines ["module Main where", "import Eligibility", "import Test.QuickCheck (quickCheckResult, isSuccess)", "import Control.Monad (unless)", "import System.Exit (exitFailure)", "main = do", "  result <- quickCheckResult (\\p x -> choose p x x == (x :: Int))", "  unless (isSuccess result) exitFailure"]
                Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility where\nchoose :: Bool -> a -> a -> a\nchoose p x y = if p then x else y\n"
                writeHackageProject project
                let package = project </> "eligibility.cabal"
                description <- TextIO.readFile package
                TextIO.writeFile package (Text.replace "base, eligibility" "base, eligibility, QuickCheck" description)
                Bytes.writeFile tests law
                (before, initial) <- run []
                case initial of
                    [mutant] -> do
                        (mutantOperator mutant, mutantOriginal mutant, mutantReplacement mutant, mutantStatus mutant) @?= ("condition-negation", "p", "not (p)", Survived)
                        assertBool (describeRun before) ("Reached by: eligibility:test:ages" `Text.isInfixOf` runStandardError before)
                        Bytes.appendFile tests "  unless (choose True 1 2 == (1 :: Int)) exitFailure\n"
                        (after, replayed) <- run ["--mutant", Text.unpack (mutantId mutant)]
                        assertEqual (describeRun after) (ExitSuccess, [(mutantId mutant, Killed)]) (runExitCode after, [(mutantId m, mutantStatus m) | m <- replayed])
                    _ -> assertFailure (describeRun before <> show initial)
        , testCase "prints the missed change, reaching suite, and replay command" $
            withEligibility $ \_ run -> do
                (result, mutants) <- run []
                boundary <- boundaryId mutants
                mapM_
                    (\line -> assertBool (describeRun result) (line `Text.isInfixOf` runStandardError result))
                    ["src/Eligibility.hs:4:31", "- eligible age minimumAge = age >= minimumAge", "+ eligible age minimumAge = age > minimumAge", "eligibility:test:ages", "Generic GHCi operator example", "infector run --mutant " <> boundary]
        , testCase "writes the phase lines, the suite's line, the count, and each measured mutant's line in order before the final report" $
            withEligibility $ \_ run -> do
                (result, mutants) <- run []
                boundary <- boundaryId mutants
                negation <- case [mutantId m | m <- mutants, mutantStatus m == Killed] of
                    [identifier] -> pure identifier
                    _ -> assertFailure (describeRun result)
                let printed = dropWhile (not . Text.isPrefixOf "infector: ") (Text.lines (runStandardError result))
                    progress =
                        [ "infector: checking the build's mutants"
                        , "infector: running 1 suite twice without a mutation"
                        , "infector: baseline eligibility:test:ages T s, deadline T s"
                        , "infector: 2 mutants selected: 2 to measure"
                        ]
                            <> zipWith
                                (\position line -> "infector: [" <> position <> "/2] " <> line <> " T s")
                                ["1", "2"]
                                (map snd (sortOn fst [(boundary, "survived src/Eligibility.hs:4:31 " <> boundary), (negation, "killed src/Eligibility.hs:4:31 " <> negation)]))
                assertEqual (describeRun result) progress (map masked (take (length progress) printed))
                assertEqual (describeRun result) ["infector: 1 killed, 1 survived"] (filter (Text.isPrefixOf "infector: ") (drop (length progress) printed))
        , testCase "GHCi evaluates each surviving operator example in the order original then mutant" $
            withEligibility $ \project run -> do
                let fullyEvaluated :: [(String, [String])]
                    fullyEvaluated =
                        [ ("(2 :: Int) + 1", ["(3,1)"])
                        , ("(2 :: Int) - 1", ["(1,3)"])
                        , ("(-7 :: Int) `div` 3", ["(-3,2)"])
                        , ("Prelude.mod (-7 :: Int) 3", ["(2,-3)"])
                        , ("(`quot` 3) (-7 :: Int)", ["(-2,-1)"])
                        , ("((-7 :: Int) `Prelude.rem`) 3", ["(-1,-2)"])
                        , ("(18 :: Int) < 18", ["(False,True)", "(False,True)"])
                        , ("(18 :: Int) <= 18", ["(True,False)", "(True,False)"])
                        , ("(18 :: Int) > 18", ["(False,True)", "(False,True)"])
                        , ("(18 :: Int) >= 18", ["(True,False)", "(True,False)"])
                        , ("id 'a' > '\\026'", ["(False,True)", "(False,True)"])
                        , ("42 <= (123 :: Integer)", ["(True,False)", "(True,False)"])
                        , ("(42 :: Int) > (- (-7))", ["(False,True)", "(False,True)"])
                        , ("'x' == 'y'", ["(True,False)"])
                        , ("'x' /= 'y'", ["(False,True)"])
                        , ("all id ([] :: [Bool])", ["(True,False)"])
                        , ("any id ([] :: [Bool])", ["(False,True)"])
                        , ("and []", ["(True,False)"])
                        , ("or []", ["(False,True)"])
                        , ("sum ([] :: [Int])", ["(0,1)"])
                        , ("product ([] :: [Int])", ["(1,0)"])
                        , ("take 1 [1,2,3 :: Int]", ["([1],[2,3])"])
                        , ("drop 1 [1,2,3 :: Int]", ["([2,3],[1])"])
                        , ("takeWhile even [2,4,3,6 :: Int]", ["([2,4],[3,6])"])
                        , ("Prelude.dropWhile even [2,4,3,6 :: Int]", ["([3,6],[2,4])"])
                        , ("min (2 :: Int) 7", ["(2,7)"])
                        , ("(2 :: Int) `Prelude.max` 7", ["(7,2)"])
                        , ("minimum [2,-4,7 :: Int]", ["(-4,7)"])
                        , ("Prelude.maximum [2,-4,7 :: Int]", ["(7,-4)"])
                        , ("minBound :: Ordering", ["(LT,GT)"])
                        , ("Prelude.maxBound :: Ordering", ["(GT,LT)"])
                        , ("( {- + -} + ) (2 :: Int) 1", ["(3,1)"])
                        , ("1 `Prelude.take` [1,2,3 :: Int]", ["([1],[2,3])"])
                        , ("id 'a' Prelude.>= '\\026'", ["(True,False)", "(True,False)"])
                        ]
                    probes =
                        [(source, map Just values) | (source, values) <- fullyEvaluated]
                            <> [ ("False || True", [Nothing, Just "(True,False)", Just "(True,False)"])
                               , ("False && True", [Just "(False,True)", Just "(False,True)", Nothing])
                               ]
                    expected = concatMap snd probes
                    expectedValues = catMaybes expected
                    names = ["probe" <> show n | n <- [1 .. length probes]]
                    bindings = [name <> " = show (" <> expression <> ")" | (name, (expression, _)) <- zip names probes]
                writeFile (project </> "src/Eligibility.hs") (unlines ("module Eligibility where" : bindings))
                writeFile (project </> "test/Main.hs") (unlines ["module Main where", "import Eligibility", "main :: IO ()", "main = mapM_ putStrLn [" <> intercalate "," names <> "]"])
                (result, mutants) <- run []
                let (conditions, operators) = partition ((== "condition-negation") . mutantOperator) mutants
                assertEqual (describeRun result) (map (maybe Equivalent (const Survived)) expected) (map mutantStatus operators)
                map (\mutant -> (mutantOriginal mutant, mutantStatus mutant)) conditions @?= [("False", Equivalent), ("True", Survived), ("False", Survived), ("True", Equivalent)]
                let output = Text.lines (runStandardError result)
                    examples =
                        [ Text.unpack example
                        | mutant <- mutants
                        , (label, example, replay) <- zip3 output (drop 1 output) (drop 2 output)
                        , "GHCi" `Text.isInfixOf` label
                        , ["infector", "run", "--mutant", mutantId mutant] `isPrefixOf` Text.words replay
                        ]
                assertEqual (describeRun result) (length expectedValues) (length examples)
                assertBool "the character boundary is executable at Char" (any ("'\\026'" `isPrefixOf`) [drop 1 example | example <- examples])
                assertBool "the numeric boundary retains its type" (any (Text.isInfixOf ":: Integer" . Text.pack) examples)
                assertBool "nested negation preserves the signed literal value" (any ("(7 :: Int)" `isInfixOf`) examples)
                (code, values, errors) <- readProcessWithExitCode "ghc" ["-ignore-dot-ghci", "-e", "mapM_ putStrLn [" <> intercalate "," ["show (" <> example <> ")" | example <- examples] <> "]"] ""
                assertEqual errors ExitSuccess code
                assertEqual "values from GHCi" expectedValues (lines values)
        , testCase "uses a direct literal from either argument of a prefix comparison" $
            withEligibility $ \project run -> do
                writeFile (project </> "src/Eligibility.hs") (unlines ["module Eligibility where", "right x = (Prelude.>) x '\\026'", "left x = ((<=) (-42 :: Integer)) x", "both = (>=) 'x' 'y'", "computed x = (>=) (id (12 :: Int)) x"])
                writeFile (project </> "test/Main.hs") (unlines ["module Main where", "import Eligibility", "main :: IO ()", "main = print [right 'a', left 0, both, computed 0]"])
                (result, mutants) <- run []
                assertEqual (describeRun result) (replicate 4 Survived <> [Equivalent] <> replicate 3 Survived) (map mutantStatus mutants)
                let linesPrinted = Text.lines (runStandardError result)
                    examples = [example | (label, example) <- zip linesPrinted (drop 1 linesPrinted), "GHCi" `Text.isInfixOf` label]
                examples
                    @?= [ "('\\026' > '\\026', '\\026' >= '\\026')"
                        , "('\\026' > '\\026', '\\026' <= '\\026')"
                        , "((-42 :: Integer) <= (-42 :: Integer), (-42 :: Integer) < (-42 :: Integer))"
                        , "((-42 :: Integer) <= (-42 :: Integer), (-42 :: Integer) > (-42 :: Integer))"
                        , "('y' >= 'y', 'y' < 'y')"
                        , "((18 :: Int) >= 18, (18 :: Int) > 18)"
                        , "((18 :: Int) >= 18, (18 :: Int) < 18)"
                        ]
        , testCase "selects each literal boundary under rebindable syntax" $
            withEligibility $ \project run -> do
                let probes :: [(String, String, [(Bool, Text.Text)])]
                    probes =
                        [ ("character x = x > '\\026'", "character 'a'", comparisons (Just "'\\026'") ">" [">=", "<="])
                        , ("integer x = (>=) x (37 :: Int)", "integer 50", comparisons (Just "(37 :: Int)") ">=" [">", "<"])
                        , ("fraction x = x < (1.25 :: Double)", "fraction 0", comparisons (Just "(1.25 :: Double)") "<" ["<=", ">="])
                        , ("negative x = (<) (-7 :: Int) x", "negative 3", comparisons (Just "(-7 :: Int)") "<" ["<=", ">="])
                        ,
                            ( "alteredInteger x = let fromInteger _ = maxBound :: Int in x > 37"
                            , "alteredInteger 0"
                            , (False, "(maxBound :: Ordering, minBound :: Ordering)") : comparisons Nothing ">" [">=", "<="]
                            )
                        , ("alteredFraction x = let fromRational _ = pi :: Double in (<=) x 1.25", "alteredFraction 4", comparisons Nothing "<=" ["<", ">"])
                        , ("alteredNegation x = let negate = id in (>=) x (-7 :: Int)", "alteredNegation 8", comparisons Nothing ">=" [">", "<"])
                        , ("otherOperand = let negate = id in (37 :: Int) > (-7)", "otherOperand", comparisons (Just "(37 :: Int)") ">" [">=", "<="])
                        ]
                    comparisons :: Maybe Text.Text -> Text.Text -> [Text.Text] -> [(Bool, Text.Text)]
                    comparisons operand original replacements =
                        let comparison op = case operand of
                                Nothing -> "(18 :: Int) " <> op <> " 18"
                                Just value -> value <> " " <> op <> " " <> value
                         in [(isJust operand, "(" <> comparison original <> ", " <> comparison replacement <> ")") | replacement <- replacements]
                    expected = concat [values | (_, _, values) <- probes]
                writeFile (project </> "src/Eligibility.hs") (unlines (["{-# LANGUAGE RebindableSyntax #-}", "module Eligibility where", "import Prelude"] <> [definition | (definition, _, _) <- probes]))
                writeFile (project </> "test/Main.hs") (unlines ["module Main where", "import Eligibility", "main = print [" <> intercalate "," [call | (_, call, _) <- probes] <> "]"])
                (result, mutants) <- run []
                assertEqual (describeRun result) (replicate (length expected) Survived) (map mutantStatus mutants)
                [(mutantOriginal mutant, mutantReplacement mutant) | mutant <- mutants, mutantOperator mutant == "extremum"] @?= [("maxBound", "minBound")]
                let output = Text.lines (runStandardError result)
                    examples = [("GHCi boundary" `Text.isPrefixOf` label, expression) | (label, expression) <- zip output (drop 1 output), "GHCi" `Text.isInfixOf` label]
                examples @?= expected
                let command = "print (and [" <> intercalate "," ["uncurry (/=) " <> Text.unpack expression | (_, expression) <- examples] <> "])"
                (code, values, errors) <- readProcessWithExitCode "ghc" ["-ignore-dot-ghci", "-e", command] ""
                assertEqual errors (ExitSuccess, "True\n") (code, values)
        , testCase "replays a comparison at its visible type and keeps an unused typed call unreached" $
            withEligibility $ \project run -> do
                writeFile (project </> "src/Eligibility.hs") (unlines ["{-# LANGUAGE TypeApplications #-}", "module Eligibility where", "eligible x = (Prelude.>=) @Word x 37", "unused = div @Int 7 3"])
                writeFile (project </> "test/Main.hs") (unlines ["module Main where", "import Eligibility", "main = print (eligible 38)"])
                (before, mutants) <- run []
                case mutants of
                    [comparison, opposite, division] -> do
                        map mutantStatus mutants @?= [Survived, Survived, NotReached]
                        (mutantOriginal opposite, mutantReplacement opposite) @?= ("(Prelude.>=)", "(Prelude.<)")
                        (mutantOriginal comparison, mutantReplacement comparison) @?= ("(Prelude.>=)", "(Prelude.>)")
                        mutantRuns division @?= Map.empty
                        let output = runStandardError before
                        mapM_ (\line -> assertBool (describeRun before) (line `Text.isInfixOf` output)) ["+ eligible x = (Prelude.>) @Word x 37", "((37 :: Word) >= (37 :: Word), (37 :: Word) > (37 :: Word))"]
                        writeFile (project </> "test/Main.hs") (unlines ["module Main where", "import Eligibility", "import Control.Monad (unless)", "import System.Exit (exitFailure)", "main = unless (eligible 37) exitFailure"])
                        (after, replayed) <- run ["--mutant", Text.unpack (mutantId comparison)]
                        assertEqual (describeRun after) [(mutantId comparison, Killed)] [(mutantId mutant, mutantStatus mutant) | mutant <- replayed]
                    _ -> assertFailure (describeRun before)
        , testCase "takes the union of reach from two passing baselines" $
            withEligibility $ \project run -> do
                Bytes.writeFile (project </> "test/Main.hs") (Bytes.unlines ["module Main where", "import Eligibility (eligible)", "import System.IO.Error (tryIOError)", "main :: IO ()", "main = do", "  previous <- tryIOError (readFile \"first-run\")", "  case previous of", "    Left _ -> writeFile \"first-run\" \"seen\"", "    Right _ -> print (eligible 19 18)"])
                (result, mutants) <- run []
                assertEqual (describeRun result) [Survived, Survived] (map mutantStatus mutants)
        , testCase "a focused replay points to the suite and the shrunk QuickCheck counterexample that killed it" $
            withEligibility $ \project run -> do
                (_, initial) <- run []
                boundary <- boundaryId initial
                createDirectory (project </> "laws")
                writeHackageProject project
                Bytes.appendFile (project </> "eligibility.cabal") (Bytes.unlines ["", "test-suite laws", "  type: exitcode-stdio-1.0", "  hs-source-dirs: laws", "  main-is: Main.hs", "  build-depends: base, eligibility, QuickCheck", "  default-language: Haskell2010"])
                Bytes.writeFile (project </> "laws/Main.hs") (Bytes.unlines ["module Main where", "import Eligibility (eligible)", "import Test.QuickCheck", "import Control.Monad (unless)", "import System.Exit (exitFailure)", "main :: IO ()", "main = do", "  result <- quickCheckResult (forAllShrink (pure (8 :: Int)) shrink (\\n -> eligible n n))", "  unless (isSuccess result) exitFailure"])
                (result, selected) <- run ["--mutant", Text.unpack boundary]
                assertEqual (describeRun result) (ExitSuccess, [Killed]) (runExitCode result, map mutantStatus selected)
                let terminal = Text.lines (runStandardError result)
                    files prefix = [Text.unpack path | line <- terminal, Just path <- [Text.stripPrefix prefix line]]
                assertBool (describeRun result) ("Killed by: eligibility:test:laws" `elem` terminal)
                case (files "Test stdout: ", files "Test stderr: ") of
                    ([output], [errors]) -> do
                        recorded <- Bytes.readFile output
                        assertBool (Bytes.unpack recorded) ("shrink" `Bytes.isInfixOf` recorded && "0" `elem` Bytes.lines recorded)
                        assertBool "stderr belongs to the same run" =<< doesFileExist errors
                    _ -> assertFailure (describeRun result)
                assertEqual "native report records the actual verdict of each suite" [Map.fromList [("eligibility:test:ages", Survived), ("eligibility:test:laws", Killed)]] (map mutantRuns selected)
        , testCase "a failure in the second baseline stops mutant testing" $
            withEligibility $ \project run -> do
                Bytes.writeFile (project </> "test/Main.hs") (Bytes.unlines ["module Main where", "import System.IO.Error (tryIOError)", "import System.Exit (exitFailure)", "main :: IO ()", "main = do", "  previous <- tryIOError (readFile \"first-run\")", "  case previous of", "    Left _ -> writeFile \"first-run\" \"seen\"", "    Right _ -> exitFailure"])
                (result, _) <- run []
                assertEqual (describeRun result) (ExitFailure 3) (runExitCode result)
        , testCase "replays a written comparison on a line with a macro operand" $
            withEligibility $ \project run -> do
                Bytes.writeFile (project </> "src/Eligibility.hs") (Bytes.unlines ["{-# LANGUAGE CPP #-}", "module Eligibility (eligible) where", "#define LIMIT minimumAge", "eligible age minimumAge = age >= LIMIT"])
                (result, selected) <- run ["--mutant", "3675ea67442a428a"]
                assertEqual (describeRun result) (ExitFailure 1, [Survived]) (runExitCode result, map mutantStatus selected)
                assertBool (describeRun result) ("+ eligible age minimumAge = age > LIMIT" `Text.isInfixOf` runStandardError result)
        , testCase "replays a qualified patch after an import hides its replacement" $
            withEligibility $ \project run -> do
                let source = project </> "src/Eligibility.hs"
                    writeImport :: Bytes.ByteString -> IO ()
                    writeImport names = Bytes.writeFile source (Bytes.unlines ["module Eligibility (eligible) where", "import Prelude", "import qualified Prelude as Bounds " <> names, "eligible :: Int -> Int -> Bool", "eligible age minimumAge = age Bounds.>= minimumAge"])
                writeImport "((>=), (>))"
                (accepted, sites) <- run []
                case sites of
                    [site] -> do
                        assertEqual (describeRun accepted) ("Bounds.>=", "Bounds.>", Survived) (mutantOriginal site, mutantReplacement site, mutantStatus site)
                        writeImport "((>=))"
                        (refused, remaining) <- run ["--mutant", Text.unpack (mutantId site)]
                        assertEqual (describeRun refused) (ExitFailure 64, []) (runExitCode refused, remaining)
                        assertBool (describeRun refused) ("replacement-not-in-scope" `Text.isInfixOf` runStandardError refused)
                        report <- Bytes.readFile (project </> ".." </> "report.json")
                        mapM_ (\field -> assertBool (Bytes.unpack report) (field `Bytes.isInfixOf` report)) [Bytes.pack (Text.unpack (mutantId site)), "\"Bounds.>=\"", "\"Bounds.>\""]
                    _ -> assertFailure (describeRun accepted)
        , testCase "explains a rejected CPP candidate by its replay ID and writes the reason to JSON" $
            withEligibility $ \project run -> do
                Bytes.writeFile (project </> "src/Eligibility.hs") (Bytes.unlines ["{-# LANGUAGE CPP #-}", "module Eligibility (eligible) where", "#define GE >=", "eligible age minimumAge = age GE minimumAge"])
                (result, selected) <- run ["--mutant", "3675ea67442a428a"]
                assertEqual (describeRun result) [] selected
                assertEqual (describeRun result) (ExitFailure 64) (runExitCode result)
                assertBool (describeRun result) ("span-text-mismatch" `Text.isInfixOf` runStandardError result)
                bytes <- Bytes.readFile (project </> ".." </> "report.json")
                mapM_ (\field -> assertBool (Bytes.unpack bytes) (field `Bytes.isInfixOf` bytes)) ["\"rejected\"", "\"3675ea67442a428a\"", "\"original\": \"GE\"", "\"exit-code\": 64"]
        , testCase "keeps a CPP comparison and its local include in a Unicode source directory" $
            withEligibility $ \project run -> do
                let directory = project </> "λ source"
                    package = project </> "eligibility.cabal"
                    source = directory </> "Eligibility.hs"
                renameDirectory (project </> "src") directory
                description <- TextIO.readFile package
                TextIO.writeFile package (Text.replace "hs-source-dirs: src" "hs-source-dirs: \"λ source\"" description)
                Bytes.writeFile (directory </> "limit.h") "#define LIMIT minimumAge\n"
                Bytes.writeFile source (Bytes.unlines ["{-# LANGUAGE CPP #-}", "module Eligibility (eligible) where", "#include \"limit.h\"", "eligible age minimumAge = age >= LIMIT"])
                (result, selected) <- run []
                assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus selected)
        , testCase "replays a literate boundary in a source directory with an apostrophe" $
            withEligibility $ \project run -> do
                let directory = project </> "reader's λ"
                    package = project </> "eligibility.cabal"
                    plain = directory </> "Eligibility.hs"
                renameDirectory (project </> "src") directory
                description <- TextIO.readFile package
                TextIO.writeFile package (Text.replace "hs-source-dirs: src" "hs-source-dirs: \"reader's λ\"" description)
                original <- Bytes.readFile plain
                Bytes.writeFile (directory </> "Eligibility.lhs") (Bytes.unlines (["The age threshold is inclusive.", ""] <> map ("> " <>) (Bytes.lines original)))
                removeFile plain
                (result, mutants) <- run ["--mutate-package", "eligibility"]
                assertEqual (describeRun result) (ExitFailure 1, [Survived, Killed]) (runExitCode result, map mutantStatus mutants)
                case [mutantId mutant | mutant <- mutants, mutantStatus mutant == Survived] of
                    [boundary] -> do
                        (replayed, selected) <- run ["--mutant", Text.unpack boundary]
                        assertEqual (describeRun replayed) (ExitFailure 1, [boundary]) (runExitCode replayed, map mutantId selected)
                        mapM_
                            (\line -> assertBool (describeRun replayed) (line `Text.isInfixOf` runStandardError replayed))
                            ["reader's λ/Eligibility.lhs:6:33", "- > eligible age minimumAge = age >= minimumAge", "+ > eligible age minimumAge = age > minimumAge"]
                    _ -> assertFailure (describeRun result)
        , testCase "records pattern guard expressions only when the suite evaluates them" $
            assertOperatorStatuses
                [ "module Eligibility (eligible) where"
                , "eligible age minimumAge"
                , "  | Just True <- Just (age >= minimumAge) = True"
                , "  | False <- odd age, True <- age > minimumAge = True"
                , "  | otherwise = False"
                ]
                (inclusiveAges <> [("True", "False", Killed)] <> unusedStrict <> [("True", "False", NotReached), ("False", "True", Killed)])
        , testCase "measures a demanded state update inside runST" $
            assertOperatorStatuses
                [ "module Eligibility (eligible) where"
                , "import Control.Monad.ST (runST)"
                , "import Data.STRef (modifySTRef', newSTRef, readSTRef)"
                , "eligible :: Int -> Int -> Bool"
                , "eligible age minimumAge = runST $ do"
                , "    ref <- newSTRef age"
                , "    modifySTRef' ref (\\n -> n + 1)"
                , "    value <- readSTRef ref"
                , "    pure (fst (value > minimumAge, age - 1 == minimumAge))"
                ]
                ([("+", "-", Killed)] <> killedStrict <> [("-", "+", NotReached), ("==", "/=", NotReached)])
        , testCase "preserves laziness of local guard bindings" $
            assertOperatorStatuses
                [ "module Eligibility (eligible) where"
                , "eligible age minimumAge"
                , "  | let used = age >= minimumAge, let unused = age > minimumAge = const used unused"
                ]
                (inclusiveAges <> unusedStrict)
        , testCase "preserves demand in lazy and strict pattern bindings" $
            assertOperatorStatuses
                [ "{-# LANGUAGE BangPatterns #-}"
                , "module Eligibility (eligible) where"
                , "eligible :: Int -> Int -> Bool"
                , "eligible age threshold ="
                , "  let ~(used, _spare) = (age + 1, age - 1)"
                , "      !((), ()) = if age == 17 && age + 2 /= 19 then error \"strict binding\" else ((), ())"
                , "  in used > threshold"
                ]
                ( [ ("+", "-", Killed)
                  , ("-", "+", NotReached)
                  , negated "age == 17" Killed
                  , negated "age == 17 && age + 2 /= 19" Killed
                  , ("==", "/=", Killed)
                  , ("&&", "||", Killed)
                  , negated "age + 2 /= 19" Killed
                  , ("+", "-", Killed)
                  , ("/=", "==", Killed)
                  ]
                    <> killedStrict
                )
        , testCase "traces only the terms a custom enumeration demands" $
            assertOperatorStatuses
                [ "module Eligibility (eligible) where"
                , "newtype Age = Age Int"
                , "instance Enum Age where"
                , "  toEnum = Age"
                , "  fromEnum (Age n) = n"
                , "  enumFromThenTo first _ _ = [first]"
                , "eligible :: Int -> Int -> Bool"
                , "eligible age limit = case [Age (age + 1), Age (age - 1) .. Age (age + 3)] of"
                , "  Age n : _ -> n > limit"
                , "  [] -> False"
                ]
                ([("+", "-", Killed), ("-", "+", NotReached), ("+", "-", NotReached)] <> killedStrict <> [("False", "True", NotReached)])
        , testCase "skips a failed comprehension pattern and the undemanded tail" $
            assertOperatorStatuses
                [ "module Eligibility (eligible) where"
                , "eligible :: Int -> Int -> Bool"
                , "eligible age limit = case"
                , "  [ n >= limit | (Just n, keep) <- [(Nothing, age > limit), (Just age, True), (Just (age + 1), True)], keep ] of"
                , "    first : _ -> first"
                , "    [] -> False"
                ]
                (inclusiveAges <> unusedStrict <> [("+", "-", NotReached), ("False", "True", NotReached)])
        , testCase "reaches the default method only through the selected instance" $
            assertOperatorStatuses
                [ "module Eligibility (eligible) where"
                , "class Rule a where"
                , "  age :: a -> Int"
                , "  allows :: a -> Int -> Bool"
                , "  allows x limit = age x >= limit"
                , "newtype Adult = Adult Int"
                , "instance Rule Adult where age (Adult n) = n"
                , "newtype Child = Child Int"
                , "instance Rule Child where"
                , "  age (Child n) = n"
                , "  allows (Child n) limit = n > limit"
                , "eligible :: Int -> Int -> Bool"
                , "eligible n = if odd n then allows (Adult n) else allows (Child n)"
                ]
                (inclusiveAges <> unusedStrict <> [negated "odd n" Survived])
        , testCase "records the evaluated branches of a multi-way conditional" $
            assertOperatorStatuses
                [ "{-# LANGUAGE MultiWayIf #-}"
                , "module Eligibility (eligible) where"
                , "eligible age minimumAge = if"
                , "  | Just True <- Just (age >= minimumAge) -> True"
                , "  | odd age -> False"
                , "  | otherwise -> age > minimumAge"
                ]
                (inclusiveAges <> [("True", "False", Killed), negated "odd age" Survived, ("False", "True", Killed)] <> unusedStrict)
        , lazyElementTest "a lazy list" "head [age >= minimumAge, age > minimumAge]"
        , lazyElementTest "a tuple" "fst (age >= minimumAge, age > minimumAge)"
        , lazyElementTest "a tuple with an expression type signature" "fst ((age >= minimumAge, age > minimumAge) :: (Bool, Bool))"
        , testCase "preserves demand through an overloaded list conversion" $
            assertOperatorStatuses
                [ "{-# LANGUAGE OverloadedLists, TypeFamilies #-}"
                , "module Eligibility (eligible) where"
                , "import GHC.Exts (IsList(..))"
                , "newtype Checks = Checks [Bool]"
                , "instance IsList Checks where"
                , "  type Item Checks = Bool"
                , "  fromList = Checks . reverse"
                , "  toList (Checks xs) = reverse xs"
                , "checks :: Int -> Int -> Checks"
                , "checks age threshold = [age >= threshold, age > threshold]"
                , "eligible a b = case checks a b of"
                , "  Checks (x : _) -> x"
                , "  Checks [] -> False"
                ]
                [(">=", ">", NotReached), (">=", "<", NotReached), (">", ">=", Survived), (">", "<=", Killed), ("False", "True", NotReached)]
        , testCase "replays only the requested mutant" $
            withEligibility $ \project run -> do
                Bytes.appendFile (project </> "src/Eligibility.hs") "\nextra :: Int -> Int\nextra n = n + 1\n"
                (_, allMutants) <- run []
                assertEqual "two comparison edits and one addition" 3 (length allMutants)
                boundary <- boundaryId allMutants
                (result, selected) <- run ["--mutant", Text.unpack boundary]
                assertEqual (describeRun result) [(boundary, Survived)] [(mutantId m, mutantStatus m) | m <- selected]
        , testCase "testing age eighteen kills the same mutant and a source edit explains its disappearance" $
            withEligibility $ \project run -> do
                (_, initial) <- run []
                boundary <- boundaryId initial
                let suite = project </> "test/Main.hs"
                original <- Bytes.readFile suite
                Bytes.writeFile suite (Bytes.unlines (init (Bytes.lines original) <> ["main = unless (not (eligible 17 18) && eligible 18 18 && eligible 19 18) exitFailure"]))
                (result, killed) <- run ["--mutant", Text.unpack boundary]
                assertEqual (describeRun result) (ExitSuccess, [(boundary, Killed)]) (runExitCode result, [(mutantId m, mutantStatus m) | m <- killed])
                assertBool (describeRun result) (("killed " <> boundary) `Text.isInfixOf` runStandardError result)
                Bytes.writeFile (project </> "src/Eligibility.hs") "module Eligibility (eligible) where\neligible :: Int -> Int -> Bool\neligible a b = not (a < b)\n"
                (missing, _) <- run ["--mutant", Text.unpack boundary]
                assertBool (describeRun missing) (runExitCode missing /= ExitSuccess && "absent from the current sources" `Text.isInfixOf` runStandardError missing)
        ]

lazyElementTest :: String -> String -> TestTree
lazyElementTest form expression =
    testCase ("measures only the demanded element of " <> form) $
        assertOperatorStatuses
            ["module Eligibility (eligible) where", Bytes.pack ("eligible age minimumAge = " <> expression)]
            (inclusiveAges <> unusedStrict)

inclusiveAges, unusedStrict, killedStrict :: [(Text.Text, Text.Text, MutantStatus)]
inclusiveAges = [(">=", ">", Survived), (">=", "<", Killed)]
unusedStrict = [(">", ">=", NotReached), (">", "<=", NotReached)]
killedStrict = [(">", ">=", Killed), (">", "<=", Killed)]

negated :: Text.Text -> MutantStatus -> (Text.Text, Text.Text, MutantStatus)
negated predicate status = (predicate, "not (" <> predicate <> ")", status)

assertOperatorStatuses :: [Bytes.ByteString] -> [(Text.Text, Text.Text, MutantStatus)] -> Assertion
assertOperatorStatuses source expected =
    withEligibility $ \project run -> do
        Bytes.writeFile (project </> "src/Eligibility.hs") (Bytes.unlines source)
        (result, selected) <- run []
        assertEqual (describeRun result) (ExitFailure 1) (runExitCode result)
        [(mutantOriginal m, mutantReplacement m, mutantStatus m) | m <- selected] @?= expected

-- | The line with each time in seconds, such as the @0.2@ of @0.2 s@, replaced by @T@, since a time differs between runs.
masked :: Text.Text -> Text.Text
masked = Text.unwords . map (\word -> if isTime word then "T" else word) . Text.words
  where
    isTime :: Text.Text -> Bool
    isTime word = case span isDigit (Text.unpack word) of
        (_ : _, ['.', digit]) -> isDigit digit
        _ -> False

boundaryId :: [Mutant] -> IO Text.Text
boundaryId mutants = case [mutantId m | m <- mutants, mutantOriginal m == ">=", mutantReplacement m == ">"] of
    [identifier] -> pure identifier
    _ -> assertFailure "expected one inclusive boundary"

withEligibility :: (FilePath -> ([String] -> IO (CapturedRun, [Mutant])) -> Assertion) -> Assertion
withEligibility action = withSystemTempDirectory "infector-eligibility" $ \temporary -> do
    scratch <- canonicalizePath temporary
    let project = scratch </> "project"
        report = scratch </> "report.json"
    copyFixture ("fixtures" </> "e2e" </> "eligibility") project
    executable <- findExecutable "infector" >>= maybe (assertFailure "missing infector executable") makeAbsolute
    plugin <- locatePluginBuild
    environment <- filter (not . isPrefixOf "INFECTOR_" . fst) <$> getEnvironment
    let run arguments = do
            present <- doesFileExist report
            when present (removeFile report)
            result <- runCaptured project executable (["run", "--plugin-package-db", pluginPackageDb plugin, "--plugin-unit-id", pluginUnitId plugin, "--report", "json=" <> report] <> arguments) environment
            written <- doesFileExist report
            mutants <- if written then concatMap reportedMutants . reportFiles <$> (readReport report >>= either (assertFailure . (describeRun result <>)) pure) else pure []
            pure (result, mutants)
    action project run
