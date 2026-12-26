{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The projection of typed expressions onto proof terms, on programs that a generator writes.
Each program holds one function of three arguments for each term, and it prints each function's result for a fixed list of arguments.
An argument holds a value or fails with its slot, and at most one argument of a call fails, so that GHC's order of evaluation can't change which failure a call shows.
The arguments are Boolean for the Boolean notation and integers for the numeric notations.
A path over a machine type takes arguments of that type instead, and a path with a flag takes a truth value as its third argument.
-}
module BooleanRegionTests (booleanRegionTests) where

import BooleanTermModel (Calculation (Compare, Quantity), Number (Literal, Minus, Plus, Slot), Outcome (Failed, Value), Path (Branch, Kept, Ordered, Tested), Predicate (Both, Complement, OneOf, Relate, Truth), Relation (AtLeast, AtMost, Equal, Greater, Less, Unequal), Term (And, Constant, If, Input, Not, Or), calculated, destination, genPair, genTerm, integerNotation, notation, outcome, pathNotation, quantity, scalarNotation)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit)
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (intercalate, nub, sort)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Harness.Session (Harness, Optimisation (O1))
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import Hedgehog (Gen, Property, annotateShow, assert, cover, evalIO, forAll, property, withShrinks, withTests, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import PluginSessions (interfaceOf, manifestSuffix)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, printing, runProgram)
import SwitchPrograms (Program (Program))
import System.Exit (ExitCode)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

booleanRegionTests :: Harness -> TestTree
booleanRegionTests harness =
    testGroup
        "Boolean regions"
        [ testCase "prints what the reference evaluator gives for a written program" $ do
            let terms = [And (Input 0) (Input 1), If (Not (Input 2)) (Constant True) (Or (Input 1) (Input 0))]
            observed <- withWorkspace $ \workspace -> do
                program <- written workspace terms
                buildPlain harness workspace O1 program
                runProgram workspace []
            observed @?= printing (expectedLines terms)
        , testCase "reads the proof inputs of a manifest and names slots in the order of their first occurrence" $ do
            let manifest :: ByteString
                manifest = "\"original\": \"+\"\n\"proofs\": [\n \"id\": \"0a\",\n  \"original\": \"&21\",\n  \"replacement\": \"&12\",\n  \"original\": \"@?0uv\"\n \"id\": \"0b\",\n  \"peer\": \"0c\",\n  \"replacement\": \"%?l01uu\"\n"
            proofMembers "original" manifest @?= [("0a", "&21"), ("0a", "@?0uv")]
            proofMembers "replacement" manifest @?= [("0a", "&12"), ("0b", "%?l01uu")]
            proofMembers "peer" manifest @?= [("0b", "0c")]
            renamed "&21|12" @?= "&01|10"
        , testProperty "gives each certified mutant a term of its function and the lines of the original" (projection harness)
        , testCase "prints what the reference evaluators give for a written program over the integers" $ do
            let order = Ordered (Slot 0) (Slot 1) (Branch (Relate Less (Slot 1) (Slot 2)) Kept Kept) Kept Kept
                guarded = Branch (OneOf (Complement (Relate Equal (Slot 0) (Literal 1))) (Truth False)) (Tested (Both (Relate AtLeast (Slot 1) (Slot 2)) (Relate Unequal (Slot 2) (Slot 0)))) (Tested (Truth True))
                functions = [Calculating (Compare AtMost (Plus (Slot 0) (Slot 0)) (Literal 1)), Calculating (Quantity (Minus (Slot 0) (Literal 2))), Scaling (Minus (Plus (Slot 0) (Slot 1)) (Slot 2)), Walking Conditional order, Scaling negated] <> [Walking form path | form <- [minBound .. maxBound], path <- [guarded, forked]] <> [Ranging domain form path | domain <- [minBound .. maxBound], (form, path) <- [(Matched, guarded), (Guarded, forked)]] <> [Flagging domain form (flagged (Relate AtLeast (Slot 0) (Slot 1))) | (domain, form) <- zip comparable [minBound .. maxBound]]
            observed <- withWorkspace $ \workspace -> do
                program <- writtenFunctions workspace functions
                buildPlain harness workspace O1 program
                runProgram workspace []
            observed @?= printing (functionLines functions)
        , testCase "writes the difference of 0 and a number as a negation and reads it as that difference" $ do
            equation <- equations [Scaling negated]
            equation @?= ["function0 a b c = (-(b + (-2)))"]
            take 1 (readings (Scaling negated)) @?= ["~-[0]+1-[0][2]"]
        , testCase "writes the branches of a path as guards and as matches with the arms of an order turned by its depth, and reads the guards down to the failure of the last one" $ do
            equation <- equations ([Walking form forked | form <- [Guarded, Matched]] <> [Walking Conditional (Ordered (Slot 0) (Slot 2) Kept Kept Kept)])
            equation @?= ["function0 a b c | (a < b), (b /= c) = if (c >= 1) then (11 + 1) else (12 + 1) | otherwise = case compare a c of { LT -> (211 + 1); EQ -> (212 + 1); GT -> (213 + 1) }", "function1 a b c = case ((a < b) && (b /= c)) of { True -> case (c >= 1) of { False -> (12 + 1); True -> (11 + 1) }; False -> case compare a c of { GT -> (23 + 1); LT -> (21 + 1); EQ -> (22 + 1) } }", "function2 a b c = case compare a c of { EQ -> (2 + 1); GT -> (3 + 1); LT -> (1 + 1) }"]
            map (take 1 . readings . (`Walking` forked)) [Guarded, Matched] @?= [["%?&<01/12?g2[1]uu?tCc02uuuPf"], ["%?&<01/12?g2[1]uuCc02uuu"]]
        , testCase "writes an even literal of Int or Word beyond the range of its machine type and an odd one within it, and reads the value that the type holds, also where the signed and the unsigned wrap differ" $ do
            let functions = [Ranging domain Conditional (Branch (Relate Less (Slot 0) (Literal 2)) Kept Kept) | domain <- [minBound .. maxBound]]
            equation <- equations functions
            equation @?= ["function0 a b c = if (a < 18446744073709551618) then (1 + 1) else (2 + 1)", "function1 a b c = if (a < 18446744073709551618) then (1 + 1) else (2 + 1)", "function2 a b c = if (a < '\\2') then (1 + 1) else (2 + 1)"]
            within <- equations [Ranging domain Conditional (Branch (Relate Less (Slot 0) (Literal 3)) Kept Kept) | domain <- [minBound .. maxBound]]
            within @?= ["function0 a b c = if (a < 3) then (1 + 1) else (2 + 1)", "function1 a b c = if (a < 3) then (1 + 1) else (2 + 1)", "function2 a b c = if (a < '\\3') then (1 + 1) else (2 + 1)"]
            map (take 1 . readings) functions @?= replicate 3 ["%?<0[2]uu"]
            [[functionLines [function] !! index | function <- functions] | index <- [16, 64]] @?= [["2", "3", "2"], ["2", "2", "3"]]
            let wrapping = [Ranging domain Conditional (Branch (Relate Less (Slot 0) (wrapped domain)) Kept Kept) | domain <- [minBound .. maxBound]]
            wraps <- equations wrapping
            wraps @?= ["function0 a b c = if (a < 18446744073709551614) then (1 + 1) else (2 + 1)", "function1 a b c = if (a < 36893488147419103230) then (1 + 1) else (2 + 1)", "function2 a b c = if (a < '\\5') then (1 + 1) else (2 + 1)"]
            map (take 1 . readings) wrapping @?= [["%?<0[-2]uu"], ["%?<0[18446744073709551614]uu"], ["%?<0[5]uu"]]
            [[functionLines [function] !! index | function <- wrapping] | index <- [16, 40]] @?= [["3", "3", "2"], ["3", "2", "2"]]
        , testCase "writes the flag of a path as its third argument alone and reads it as an inequality with 0" $ do
            let functions = [Flagging Nothing form (flagged (Relate Less (Slot 0) (Slot 1))) | form <- [Guarded, Matched]]
            equation <- equations functions
            equation @?= ["function0 a b c | c, (a < b) = (1 + 1) | not (c) = (21 + 1) | (a < b) = (221 + 1) | otherwise = (2221 + 1)", "function1 a b c = case (c && (a < b)) of { True -> (1 + 1); False -> case not (c) of { False -> case (a < b) of { True -> (221 + 1); False -> (222 + 1) }; True -> (21 + 1) } }"]
            map (take 1 . readings) functions @?= [["%?&/2[0]<01u?!/2[0]u?<01u?tuPf"], ["%?&/2[0]<01u?!/2[0]u?<01uu"]]
            map (functionLines (take 1 functions) !!) [40, 42, 48, 57] @?= ["22", "1", "2222", "2"]
        , testCase "reads a guard path in each notation that can hold one of its parts" $ do
            let (path, ends) = splitAt 9 (readings (Walking Conditional (Branch (Relate Less (Slot 2) (Literal 12)) Kept Kept)))
            path @?= ["%?<2[12]uu", "?<2[12]uu", "%?<2[12]uu", "<2[12]", "#<x[12]", "~2", "#x", "~[12]", "#[12]"]
            ends @?= ["~+[1][1]", "#+[1][1]", "~[1]", "#[1]", "~[1]", "#[1]", "~+[2][1]", "#+[2][1]", "~[2]", "#[2]", "~[1]", "#[1]"]
            map canonical ["%?<2[12]uu", "~+2-1[12]"] @?= ["%?<0[BC]uu", "~+0-1[BC]"]
        , testCase "gives the notation of a whole function as its first reading" $
            concatMap (take 1 . readings) [Calculating (Quantity (Slot 0)), Scaling (Plus (Slot 1) (Literal 0)), Walking Guarded (Tested (Truth True)), Calculating (Compare Greater (Slot 0) (Literal 2)), Walking Matched (Branch (Truth False) (Tested (Relate AtLeast (Slot 1) (Slot 2))) (Tested (Relate Less (Slot 0) (Slot 1)))), Walking Conditional (Ordered (Slot 0) (Slot 1) (Tested (Relate AtMost (Slot 0) (Slot 1))) (Tested (Truth False)) (Tested (Truth True)))] @?= ["#x", "~+1[0]", "%Pt", "#>x[2]", "%?fPg12P<01", "%Cc01Pl01PfPt"]
        , testCase "runs both mutants of a pair proof to the same lines, which the original doesn't print" $ do
            let functions = [Walking Conditional (Branch (Relate Less (Slot 0) (Slot 1)) Kept Kept)]
            (manifest, _, paired) <- certifiedRuns harness O1 (`writtenFunctions` functions)
            map snd (proofMembers "peer-replacement" manifest) @?= ["%?g01uu"]
            map (uncurry (==)) paired @?= [True]
            map ((== printing (functionLines functions)) . fst) paired @?= [False]
        , testCase "proves a mutant of a path beyond 64 tokens in the branch notation, which no reading holds, and runs each certified mutant to the lines of the original" $ do
            let end = Tested (Relate Less (Slot 0) (Slot 1))
                order below = Ordered (Slot 0) (Slot 1) below below below
                long = Walking Conditional (Branch (Truth True) (order (order end)) (order (order end)))
            (manifest, runs, _) <- certifiedRuns harness O1 (`writtenFunctions` [long])
            filter ((== "@") . take 1) (nub (map (Text.unpack . snd) (proofMembers "original" manifest))) @?= ["@?tuu"]
            filter ((== "@") . take 1) (readings long) @?= []
            nub runs @?= [printing (functionLines [long])]
        , testCase "certifies no mutant by taking the failure of the last guard for the result False" $ do
            let source :: [String]
                source =
                    [ "{-# LANGUAGE MultiWayIf #-}"
                    , "module Main (main) where"
                    , "import Control.Exception (PatternMatchFail (PatternMatchFail), evaluate, try)"
                    , "decide, matched, chosen, repeated, mixed, kept :: Bool -> Bool -> Bool"
                    , "decide a b"
                    , "    | a && not b = True"
                    , "    | b && a = False"
                    , "decide _ _ = True"
                    , "matched a b = case a of { _ | a && not b -> True | b && a -> False; _ -> True }"
                    , "chosen a b = if | a && not b -> True | b && a -> False"
                    , "repeated a b | a && a = True | b = False"
                    , "repeated _ _ = True"
                    , "mixed a b | a && not b = True | True, b && a = False"
                    , "mixed _ _ = True"
                    , "kept a _ | a = a | True = a"
                    , "main :: IO ()"
                    , "main = mapM_ observe [function a b | function <- [decide, matched, chosen, repeated, mixed, kept], a <- [False, True], b <- [False, True]]"
                    , "  where observe result = try (evaluate result) >>= putStrLn . either (\\(PatternMatchFail _) -> \"none\") show"
                    ]
            certifiesExactly harness (writtenLines source) ["%?&/0[0]/0[0]Pt?/1[0]Pfu", "?00?t0f"] (concat [["True", "True", "True", "False"], ["True", "True", "True", "False"], ["none", "none", "True", "False"], ["True", "False", "True", "True"], ["True", "True", "True", "False"], ["False", "False", "True", "True"]])
        , testCase "proves no mutant under one guarded alternative, a pattern guard, or a let guard" $ do
            let source :: [String]
                source =
                    [ "module Main (main) where"
                    , "single, matched, bound, control :: Integer -> Integer -> Integer"
                    , "single _ c | (c < 4) = if (c <= 4) then (1 + 1) else (2 + 1)"
                    , "single _ _ = (3 + 1)"
                    , "matched a c | Just True <- Just (a < c), (c <= 2) = (1 + 1) | (c < 2) = (2 + 1) | otherwise = (3 + 1)"
                    , "bound a c | let { d = a }, (c <= 3) = (d + 1) | (c < 3) = (2 + 1) | otherwise = (3 + 1)"
                    , "control _ c | (c <= 1) = (1 + 1) | (c < 1) = (2 + 1) | otherwise = (3 + 1)"
                    , "main :: IO ()"
                    , "main = mapM_ print [[function a c | a <- [0, 3], c <- [1 .. 4]] | function <- [single, matched, bound, control]]"
                    ]
            certifiesExactly harness (writtenLines source) ["%?l0[1]u?<0[1]u?tuPf"] ["[2,2,2,4,2,2,2,4]", "[2,2,4,4,3,4,4,4]", "[1,1,1,4,4,4,4,4]", "[2,4,4,4,2,4,4,4]"]
        , testCase "proves no mutant by sums or differences over Int, Word, or a Char with an instance of Num" $ do
            let kinds :: [(String, String, String, String)]
                kinds = [(kind, "fromInteger", "0", "1") | kind <- ["Integer", "Int", "Word"]] <> [("Char", "toEnum . fromInteger . flip mod 256", "'\\0'", "'\\1'")]
                source :: [String]
                source =
                    [ "module Main (main) where"
                    , "instance Num Char where"
                    , "  a + b = toEnum ((fromEnum a + fromEnum b) `mod` 256)"
                    , "  a - b = toEnum ((fromEnum a - fromEnum b) `mod` 256)"
                    ]
                        <> concat [["sum" <> kind <> ", difference" <> kind <> " :: " <> kind <> " -> Bool", "sum" <> kind <> " a = a + a + a < " <> one, "difference" <> kind <> " a = ((" <> zero <> " - a) - a) - a < " <> one] | (kind, _, zero, one) <- kinds]
                        <> ["main :: IO ()", "main = mapM_ print [" <> intercalate ", " ["map (" <> function <> kind <> " . " <> placing <> ") [0, 1, -6148914691236517205, 6148914691236517205]" | (kind, placing, _, _) <- kinds, function <- ["sum", "difference"]] <> "]"]
            certifiesExactly harness (writtenLines source) ["#<++xxx[1]", "#<---[0]xxx[1]"] (map show [[True, False, True, False], [True, True, False, True], [True, False, False, True], [True, True, True, False], [True, False, False, False], [True, False, False, False], [True, False, False, False], [True, False, False, False]])
        , testCase "reads a literal of Int or Word below 2 to the power 256 and none at that power" $ do
            let literals :: [(String, String, Integer)]
                literals = [(name <> kind, kind, value) | kind <- ["Int", "Word"], (name, value) <- [("below", 2 ^ (256 :: Int) - 1), ("beyond", 2 ^ (256 :: Int))]]
                source :: [String]
                source =
                    ["module Main (main) where"]
                        <> concat [[name <> " :: " <> kind <> " -> Integer", name <> " a | (a <= " <> show value <> ") = (1 + 1) | (a < " <> show value <> ") = (2 + 1) | otherwise = (3 + 1)"] | (name, kind, value) <- literals]
                        <> ["main :: IO ()", "main = mapM_ print [" <> intercalate ", " ["map (" <> name <> " . fromInteger) [-2 .. 1]" | (name, _, _) <- literals] <> "]"]
            certifiesExactly harness (writtenLines source) ["%?l0[-1]u?<0[-1]u?tuPf", "%?l0[18446744073709551615]u?<0[18446744073709551615]u?tuPf"] ["[2,2,4,4]", "[2,2,2,4]", "[2,2,2,2]", "[4,4,2,4]"]
        , testCase "proves no mutant below a negation over Int or Word" $ do
            let kinds :: [(String, String)]
                kinds = [("Integer", "<"), ("Int", "<="), ("Word", "<=")]
                source :: [String]
                source =
                    ["module Main (main) where"]
                        <> concat [["negated" <> kind <> " :: " <> kind <> " -> " <> kind <> " -> Integer", "negated" <> kind <> " a b | (a " <> relation <> " b) = (1 + 1) | ((-b) < (-a)) = (2 + 1) | ((-a) < (-b)) = (3 + 1) | otherwise = (4 + 1)"] | (kind, relation) <- kinds]
                        <> ["main :: IO ()", "main = mapM_ print [" <> intercalate ", " ["[negated" <> kind <> " (fromInteger a) (fromInteger b) | (a, b) <- pairs]" | (kind, _) <- kinds] <> "]", "  where pairs = [(0, 1), (1, 0), (1, 1), (1, -9223372036854775808)]"]
            certifiesExactly harness (writtenLines source) ["%?<01u?<-[0]1-[0]0u?<-[0]0-[0]1u?tuPf"] ["[2,4,5,4]", "[2,4,2,3]", "[2,3,2,2]"]
        , testCase "reads the identity that a condition switch inserts and refuses a written one in both notations of a condition" $ do
            let source :: [String]
                source =
                    [ "module Main (main) where"
                    , "repeated, written :: Bool -> Integer"
                    , "repeated c = if (c || c) then (1 + 1) else (2 + 1)"
                    , "written c = if (id c && c) then (1 + 1) else (2 + 1)"
                    , "inverse, writtenInverse :: Bool -> Bool"
                    , "inverse c = if (c && c) then False else True"
                    , "writtenInverse c = if (id c || c) then False else True"
                    , "main :: IO ()"
                    , "main = mapM_ print [map repeated [False, True], map written [False, True]] >> mapM_ print [map inverse [False, True], map writtenInverse [False, True]]"
                    ]
            certifiesExactly harness (writtenLines source) ["%?|/0[0]/0[0]uu", "?&00ft"] ["[3,2]", "[3,2]", "[True,False]", "[True,False]"]
        , testCase "proves a mutant over eight names and none over nine" $ do
            let names, source :: [String]
                names = map pure ['a' .. 'i']
                source =
                    [ "module Main (main) where"
                    , "eight :: " <> concat (replicate 8 "Bool -> ") <> "Bool"
                    , "eight " <> unwords (take 8 names) <> " = " <> conjunction (take 8 names <> ["h"])
                    , "nine :: " <> concat (replicate 9 "Bool -> ") <> "Bool"
                    , "nine " <> unwords names <> " = (a && i) && (" <> conjunction (take 7 (drop 1 names)) <> ")"
                    , "sumOfEight :: " <> concat (replicate 8 "Integer -> ") <> "Integer"
                    , "sumOfEight " <> unwords (take 8 names) <> " = " <> intercalate " + " (take 8 names <> ["0"])
                    , "sumOfNine :: " <> concat (replicate 9 "Integer -> ") <> "Integer"
                    , "sumOfNine " <> unwords names <> " = " <> intercalate " + " (names <> ["0"])
                    , "main :: IO ()"
                    , "main = mapM_ print [map (eight " <> unwords (replicate 7 "True") <> ") [False, True], map (nine " <> unwords (replicate 8 "True") <> ") [False, True]] >> mapM_ print [sumOfEight " <> unwords (map show [1 :: Int .. 8]) <> ", sumOfNine " <> unwords (map show [1 :: Int .. 9]) <> "]"
                    ]
                conjunction :: [String] -> String
                conjunction = foldr1 (\left right -> left <> " && (" <> right <> ")")
            certifiesExactly harness (writtenLines source) ["&0&1&2&3&4&5&6&77", "~++++++++01234567[0]"] ["[False,True]", "[False,True]", "36", "45"]
        , testCase "proves a mutant of a sum of 63 tokens and none of a sum of 65" $ do
            let sums = [Calculating (Quantity (Plus (foldl1 Plus (replicate count (Slot 0))) (Literal 0))) | count <- [31, 32]]
            certifiesExactly harness (`writtenFunctions` sums) ["#" <> replicate 31 '+' <> replicate 31 'x' <> "[0]"] (functionLines sums)
        , testCase "writes the guards of a multi-way if and proves a mutant under all of them" $ do
            let functions = [Walking Gated (Branch (Both (Relate Less (Slot 0) (Slot 1)) (Relate AtMost (Slot 0) (Slot 1))) Kept (Branch (Relate Less (Slot 0) (Slot 1)) Kept Kept))]
            equation <- equations functions
            equation @?= ["function0 a b c = if | (a < b), (a <= b) -> (1 + 1) | (a < b) -> (21 + 1) | otherwise -> (221 + 1)"]
            certifiesExactly harness (`writtenFunctions` functions) ["%?&<01l01u?<01u?tuPf"] (functionLines functions)
        , testCase "proves a mutant of a path with a flag beside arguments of Integer, Int, Word, and Char" $ do
            let functions = [Flagging domain Conditional (flagged (Relate relation (Slot 0) (Slot 1))) | (domain, relation) <- zip comparable [Less, AtMost, Greater, AtLeast]]
            certifiesExactly harness (`writtenFunctions` functions) ["%?&/2[0]" <> [symbol] <> "01u?!/2[0]u?" <> [symbol] <> "01uu" | symbol <- ['<', 'l', '>', 'g']] (functionLines functions)
        , freeKindsTest
        , testProperty "gives each certified mutant over the integers a reading of its function and the lines of the original" (numericProjection harness)
        ]

{- | The plugin's proof inputs for a generated program, whose last two functions always have one certified mutant each.
The first of the two holds guards that can fail, so a reading of that failure as a result gives a term of no function.
The original term of each input in the Boolean notation is the term of one function or of one of its subterms.
The comparison is up to the names of the slots, which the plugin assigns in the order of GHC's names.
A function of more than 64 nodes is outside the notation, so the plugin proves its mutants over a subterm or with another notation.
The run with each certified mutant prints the lines that the reference evaluator gives for the original terms.
Each case compiles a program, so the property doesn't shrink a failure.
-}
projection :: Harness -> Property
projection harness = withTests 8 . withShrinks 0 . property $ do
    generated <- forAll (Gen.list (Range.linear 1 3) (Gen.choice [repeating, Gen.resize 24 (snd <$> genPair 3)]))
    optimisation <- forAll Gen.enumBounded
    let terms = generated <> [If (Input 0) (Constant True) (If (And (Input 1) (Input 1)) (Constant False) (Constant True)), And (Input 0) (Input 0)]
    (manifest, runs, paired) <- evalIO (certifiedRuns harness optimisation (`written` terms))
    let inputs = proofMembers "original" manifest
    annotateShow inputs
    for_ paired (uncurry (===))
    cover 50 "more certified mutants than those of the last two functions" (length (nub (map fst inputs)) > 2)
    assert (not (null inputs))
    for_ [original | (_, original) <- inputs, not (any (`Text.isPrefixOf` original) ["%", "~", "@", "#"])] $ \original ->
        assert (renamed (Text.unpack original) `elem` map (renamed . notation) (concatMap subterms terms))
    runs === map (const (printing (expectedLines terms))) runs
  where
    subterms :: Term -> [Term]
    subterms term =
        term : case term of
            Not inner -> subterms inner
            And left right -> concatMap subterms [left, right]
            Or left right -> concatMap subterms [left, right]
            If test yes no -> concatMap subterms [test, yes, no]
            _ -> []

{- | Builds the program that the action writes with the plugin, and gives the manifest with two lists of runs.
The first list holds the run of each mutant that has a proof input with an original term.
The second holds the runs of both mutants of each pair proof, which claims that the two agree with each other.
-}
certifiedRuns :: Harness -> Optimisation -> (Workspace -> IO Program) -> IO (ByteString, [Run], [(Run, Run)])
certifiedRuns harness optimisation write = withWorkspace $ \workspace -> do
    program <- write workspace
    (result, _) <- buildInstrumented harness workspace optimisation program ["Main.hs"]
    manifest <- ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Main"
    let run :: Text -> IO Run
        run = runProgram workspace . activeEnvironment . Text.unpack
    runs <- traverse run (nub (map fst (proofMembers "original" manifest)))
    paired <- traverse (\(mutant, peer) -> (,) <$> run mutant <*> run peer) (proofMembers "peer" manifest)
    pure (manifest, runs, paired)

{- | Builds the program that the action writes with the plugin, and compares its certified mutants with both lists.
The first list holds the original term of each proof input, up to the names of the slots.
The second holds the lines of the original program, which the run of each certified mutant must print.
-}
certifiesExactly :: Harness -> (Workspace -> IO Program) -> [String] -> [String] -> Assertion
certifiesExactly harness write terms printed = do
    (manifest, runs, paired) <- certifiedRuns harness O1 write
    (sort (nub (map (canonical . Text.unpack . snd) (proofMembers "original" manifest))), nub runs) @?= (sort (map canonical terms), [printing printed])
    for_ paired (uncurry (@?=))

-- | Writes these lines into the workspace as the one module of a program.
writtenLines :: [String] -> Workspace -> IO Program
writtenLines source workspace = Program (workspaceRoot workspace) ["Main.hs"] [] <$ writeFile (workspaceRoot workspace </> "Main.hs") (unlines source)

-- | What a run of a program gives: its exit code, its output, and its errors.
type Run :: Type
type Run = (ExitCode, String, String)

{- | The plugin's proof inputs for a generated program over the integers, whose last eleven functions always have a certified mutant.
Four free functions come before them in every program: a comparison, a number, a path that ends at conditions, and a path that ends at sums.
A program holds each of the four with probability 1, so no kind of free function depends on the draw of the eight programs.
A free path takes one of the four forms, and the last eleven functions hold each form.
Three of the last four functions take arguments of @Int@, of @Word@, and of @Char@, and the last function takes a truth value.
The manifest holds the notation of each of the last eleven functions.
The replacement of one input in the guard path notation holds a changed end, since a mutant of the sum at an end that no argument reaches keeps every result.
The original term of each input is a reading of a part of one function, up to the names of the slots.
The comparison leaves out an original in the branch notation, which the plugin takes for a free path of more than 64 tokens.
The run with each certified mutant prints the lines that the reference evaluators give for the original functions.
The runs of both mutants of each pair proof print the same lines.
-}
numericProjection :: Harness -> Property
numericProjection harness = withTests 8 . withShrinks 0 . property $ do
    free <- forAll genFree
    decided <- forAll (concat <$> sequence [genDecided, traverse genRanged [minBound .. maxBound], pure <$> genFlagged])
    optimisation <- forAll Gen.enumBounded
    let functions = free <> decided
    (manifest, runs, paired) <- evalIO (certifiedRuns harness optimisation (`writtenFunctions` functions))
    let inputs = proofMembers "original" manifest
        originals = map (canonical . Text.unpack . snd) inputs
    annotateShow inputs
    cover 75 "programs with a pair proof" (not (null paired))
    for_ paired (uncurry (===))
    assert (or [Text.any (== 'v') replacement | (_, replacement) <- proofMembers "replacement" manifest, "%" `Text.isPrefixOf` replacement])
    for_ (concatMap (take 1 . readings) decided) $ \whole -> assert (canonical whole `elem` originals)
    for_ (filter ((/= "@") . take 1) originals) $ \original -> assert (original `elem` map canonical (concatMap readings functions))
    runs === map (const (printing (functionLines functions))) runs

{- | Seven functions with a mutant that the plugin certifies under the whole function.
The integer and the scalar notation have one function each, and the guard path notation has a path that ends at sums and a path that ends at conditions.
No integer makes twice a number equal to 1, so the inclusive comparison of both is the strict one.
A sum with 0 is the difference with 0, and the scalar function holds that sum over the negation of its first argument.
The lower branch of an order decides the inclusive form of that order.
The next two functions hold guards and matches on the truth values, in which an equation or its failure decides a comparison below it.
The second guard is a conjunction, and the guards end at @otherwise@.
The last function holds a multi-way @if@, whose first two guards leave no argument for its @otherwise@.
The sizes keep each whole function within the 64 tokens of a notation.
-}
genDecided :: Gen [Function]
genDecided = Gen.resize 6 $ do
    single <- genNatural 1
    several <- genNatural 3
    (left, right) <- (,) <$> genOperand <*> genOperand
    rest <- Gen.resize 4 (genEnded (pure Kept))
    pure
        [ Calculating (Compare AtMost (Plus single single) (Literal 1))
        , Scaling (Plus (Plus (Plus (Minus (Literal 0) (Slot 0)) (Slot 1)) several) (Literal 0))
        , Walking Conditional (Ordered left right (Branch (Relate AtMost left right) Kept Kept) rest Kept)
        , Walking Conditional (Ordered left right (Tested (Relate AtMost left right)) (Tested (Truth False)) (Tested (Truth True)))
        , Walking Guarded (Branch (Relate Equal left right) Kept (Branch (Both (Relate Unequal left right) (Relate AtMost left right)) Kept rest))
        , Walking Matched (Branch (Relate Equal left right) (Branch (Relate AtMost left right) Kept Kept) (Branch (Relate Unequal left right) Kept Kept))
        , Walking Gated (Branch (Relate Greater left right) Kept (Branch (Relate AtMost left right) Kept Kept))
        ]

{- | A path over a machine type with a mutant that the plugin certifies under the whole function.
An order relates an argument to a literal, and its lower branch decides the inclusive form of that order.
The three machine types take the literals 0, 2, and 3, and the arguments of the calls reach each branch of the order.
No other path of a program orders an argument against one of those literals, so no other function has the notation of this path.
The branch of equal operands relates the argument to an argument, and the upper branch relates it to the literal 1 and then to the literal of 'wrapped'.
The program writes an even literal of @Int@ or @Word@ beyond the range of its type and an odd literal within the range.
The plugin reads the value that the type holds for both, so each program holds both spellings for both types.
-}
genRanged :: Domain -> Gen Function
genRanged domain = do
    (slot, other) <- (,) <$> argument <*> argument
    relation <- Gen.enumBounded
    form <- Gen.enumBounded
    pure (Ranging domain form (Ordered slot bound (Branch (Relate AtMost slot bound) Kept Kept) (Branch (Relate relation slot other) Kept Kept) (Branch (Relate AtMost slot (Literal 1)) Kept (Branch (Relate AtMost slot (wrapped domain)) Kept Kept))))
  where
    bound :: Number
    bound = Literal ([0, 2, 3] !! fromEnum domain)
    argument :: Gen Number
    argument = Slot <$> Gen.int (Range.constant 0 2)

{- | A literal whose spelling beyond the range has a residue in the upper half of the 64 bits, so its signed and its unsigned wrap differ.
@Int@ holds -2 and @Word@ holds 2 ^ 64 - 2 for the spellings that a program writes.
A reading that wraps either type as the other gives another literal than the model.
A character has no wrap, so its literal is the code 5.
-}
wrapped :: Domain -> Number
wrapped domain = Literal ([-2, 2 ^ (64 :: Int) - 2, 5] !! fromEnum domain)

-- | A path with a flag over a comparison of the first two arguments, of one type and in one form.
genFlagged :: Gen Function
genFlagged = Flagging <$> Gen.element comparable <*> Gen.enumBounded <*> (flagged . (\relation -> Relate relation (Slot 0) (Slot 1)) <$> Gen.enumBounded)

{- | A path with a flag and an end that no argument reaches, so the plugin certifies a mutant of that end under the whole function.
The end lies where the conjunction of the flag and the condition fails while both of them hold.
-}
flagged :: Predicate -> Path
flagged test = Branch (Both flag test) Kept (Branch (Complement flag) Kept (Branch test Kept Kept))

-- | The kinds of the free functions of a program, which no draw changes.
freeKindsTest :: TestTree
freeKindsTest = testProperty "draws four free functions of fixed kinds for each program" . property $ do
    free <- forAll genFree
    map kind free === ["comparison", "number", "conditions", "sums"]
  where
    kind :: Function -> String
    kind function = case function of
        Calculating Compare{} -> "comparison"
        Walking _ path -> if 'P' `elem` pathNotation path then "conditions" else "sums"
        _ -> "number"

{- | Four free functions with literals up to 3: a comparison, a number, a path that ends at conditions, and a path that ends at sums.
The conditions of a path relate few operands so that one condition often decides another.
-}
genFree :: Gen [Function]
genFree = Gen.resize 6 (sequence [Calculating <$> comparison, Gen.choice [Calculating . Quantity <$> genNatural 1, Scaling <$> genNatural 3], Walking <$> Gen.enumBounded <*> genEnded (Tested <$> genCondition), Walking <$> Gen.enumBounded <*> genEnded (pure Kept)])
  where
    comparison :: Gen Calculation
    comparison = Compare <$> Gen.element [Less, AtMost, Greater, AtLeast] <*> genNatural 1 <*> genNatural 1

-- | A number over the first slots, whose literals a program writes without a sign, and whose differences of 0 and a number it writes as negations.
genNatural :: Int -> Gen Number
genNatural slots = Gen.recursive Gen.choice [Slot <$> Gen.int (Range.constant 0 (slots - 1)), Literal <$> Gen.integral (Range.constant 0 3)] [Gen.subterm2 number number Plus, Gen.subterm2 number number Minus, Gen.subterm number (Minus (Literal 0))]
  where
    number = genNatural slots

-- | One of the few operands that the conditions and the orders of a path relate.
genOperand :: Gen Number
genOperand = Gen.element [Slot 0, Slot 1, Slot 2, Literal 1]

-- | A condition over the operands of a path.
genCondition :: Gen Predicate
genCondition = Gen.recursive Gen.choice [Relate <$> Gen.enumBounded <*> genOperand <*> genOperand, Truth <$> Gen.bool] [Gen.subterm genCondition Complement, Gen.subterm2 genCondition genCondition Both, Gen.subterm2 genCondition genCondition OneOf]

-- | A path whose every end comes from the generator.
genEnded :: Gen Path -> Gen Path
genEnded end =
    Gen.recursive
        Gen.choice
        [end]
        [ Gen.subtermM2 path path (\yes no -> (\test -> Branch test yes no) <$> genCondition)
        , Gen.subtermM3 path path path (\lower equal upper -> (\left right -> Ordered left right lower equal upper) <$> genOperand <*> genOperand)
        ]
  where
    path = genEnded end

{- | Every notation that can hold a part of the function.
A part has one reading for each such notation, so the list also holds readings that the plugin never writes.
-}
readings :: Function -> [String]
readings function = case function of
    Calculating calculation@(Quantity number) -> integerNotation calculation : numberReadings number
    Calculating calculation@(Compare _ left right) -> integerNotation calculation : concatMap numberReadings [left, right]
    Scaling number -> numberReadings number
    Walking form path -> concatMap pathReadings (paths (route form path)) <> concatMap numberReadings (ends [] (route form path))
    Ranging _ form path -> readings (Walking form path)
    Flagging _ form path -> readings (Walking form path)
  where
    ends :: [Int] -> Path -> [Number]
    ends taken path = case path of
        Kept -> [ending taken]
        Branch _ yes no -> ends (taken <> [0]) yes <> ends (taken <> [1]) no
        Ordered _ _ lower equal upper -> concat (zipWith (\index -> ends (taken <> [index])) [0 ..] [lower, equal, upper])
        _ -> []
    numberReadings number = concat [[scalarNotation part, integerNotation (Quantity part)] | part <- numbers number]
    numbers number =
        number : case number of
            Plus left right -> concatMap numbers [left, right]
            Minus left right -> concatMap numbers [left, right]
            _ -> []
    paths path = case path of
        Branch _ yes no -> path : concatMap paths [yes, no]
        Ordered _ _ lower equal upper -> path : concatMap paths [lower, equal, upper]
        Tested _ -> [path]
        _ -> []
    pathReadings path =
        pathNotation path : filter (/= 'P') (drop 1 (pathNotation path)) : case path of
            Tested predicate -> concatMap predicateReadings (predicates predicate)
            Branch test _ _ -> concatMap predicateReadings (predicates test)
            _ -> []
    predicates predicate =
        predicate : case predicate of
            Complement inner -> predicates inner
            Both left right -> concatMap predicates [left, right]
            OneOf left right -> concatMap predicates [left, right]
            _ -> []
    predicateReadings predicate =
        pathNotation (Branch predicate Kept Kept) : drop 2 (pathNotation (Tested predicate)) : case predicate of
            Relate relation left right -> integerNotation (Compare relation left right) : concatMap numberReadings [left, right]
            _ -> []

-- | A notation with its slots named in the order of their first occurrence, and with the digits of its literals as letters that the naming leaves alone.
canonical :: String -> String
canonical = renamed . shielded
  where
    shielded :: String -> String
    shielded text = case break (== '[') text of
        (before, []) -> before
        (before, literal) -> before <> map lettered (takeWhile (/= ']') literal) <> shielded (dropWhile (/= ']') literal)
    lettered :: Char -> Char
    lettered character = if isDigit character then toEnum (fromEnum character + 17) else character

-- | A term that repeats a subterm so that a swap of its connective or a negation of its condition keeps its outcomes.
repeating :: Gen Term
repeating = do
    inner <- Gen.resize 8 (genTerm 3)
    test <- Gen.resize 8 (genTerm 3)
    Gen.element [And inner inner, Or inner inner, If test inner inner, Not (Or inner inner), And test (Or inner inner)]

-- | The id of the mutant and the value of the named member, for each proof input that the manifest lists with that member.
proofMembers :: Text -> ByteString -> [(Text, Text)]
proofMembers wanted manifest = pairs "" (drop 1 (dropWhile (not . Text.isInfixOf "\"proofs\"") (Text.lines (decodeUtf8Lenient manifest))))
  where
    pairs :: Text -> [Text] -> [(Text, Text)]
    pairs _ [] = []
    pairs mutant (line : rest)
        | Just value <- member "id" line = pairs value rest
        | Just value <- member wanted line = (mutant, value) : pairs mutant rest
        | otherwise = pairs mutant rest
    member :: Text -> Text -> Maybe Text
    member name line = Text.takeWhile (/= '"') <$> Text.stripPrefix ("\"" <> name <> "\": \"") (Text.stripStart line)

-- | The notation with its slots named in the order of their first occurrence.
renamed :: String -> String
renamed text = map (\character -> fromMaybe character (lookup character names)) text
  where
    names = zip (nub (filter (`elem` ['0' .. '7']) text)) ['0' ..]

-- | The arguments of each call: every choice of true, false, or a failure for the three slots with at most one failure.
arguments :: [[Maybe Bool]]
arguments = [choice | choice <- traverse (const [Just True, Just False, Nothing]) [0 :: Int .. 2], length (filter isNothing choice) <= 1]

-- | The lines that the program of these terms prints: the outcome of each term for each choice of arguments.
expectedLines :: [Term] -> [String]
expectedLines terms = [shown (outcome (\slot -> maybe (Failed slot) Value (choice !! slot)) term) | term <- terms, choice <- arguments]
  where
    shown result = case result of
        Value value -> show value
        Failed slot -> show slot

{- | Writes the program of these terms into the workspace and gives it with its one module.
A function writes two nested conditions as guards, whose failure falls through to a second equation, unless the second condition is the constant @True@.
-}
written :: Workspace -> [Term] -> IO Program
written workspace terms = do
    writeFile (workspaceRoot workspace </> "Main.hs") . unlines $
        ["module Main (main) where", "import Control.Exception (ErrorCall (ErrorCall), evaluate, try)"]
            <> concat [(name <> " :: Bool -> Bool -> Bool -> Bool") : map ((name <> " a b c") <>) (bodies term) | (name, term) <- zip names terms]
            <> [ "main :: IO ()"
               , "main = mapM_ observe [function (pick 0 x) (pick 1 y) (pick 2 z) | function <- [" <> intercalate ", " (take (length terms) names) <> "], (x, y, z) <- " <> show [(code x, code y, code z) | [x, y, z] <- arguments] <> "]"
               , "  where"
               , "    observe result = try (evaluate result) >>= putStrLn . either (\\(ErrorCall slot) -> slot) show"
               , "    pick :: Int -> Int -> Bool"
               , "    pick slot choice = case choice of { 0 -> False; 1 -> True; _ -> error (show slot) }"
               ]
    pure (Program (workspaceRoot workspace) ["Main.hs"] (expectedLines terms))
  where
    names = ["function" <> show index | index <- [0 :: Int ..]]
    code :: Maybe Bool -> Int
    code = maybe 2 fromEnum
    bodies term = case term of
        If test yes (If other no rest) | other /= Constant True -> [" | " <> expression test <> " = " <> expression yes <> " | " <> expression other <> " = " <> expression no, " = " <> expression rest]
        _ -> [" = " <> expression term]
    expression term = case term of
        Constant value -> show value
        Input slot -> [toEnum (fromEnum 'a' + slot)]
        Not inner -> "not (" <> expression inner <> ")"
        And left right -> "(" <> expression left <> " && " <> expression right <> ")"
        Or left right -> "(" <> expression left <> " || " <> expression right <> ")"
        If test yes no -> "(if " <> expression test <> " then " <> expression yes <> " else " <> expression no <> ")"

{- | A function of a program over the integers: a calculation over its first argument, a number, or a guard path in one form.
Each function takes three integers, and a path ends either at sums of two literals alone or at conditions alone.
A path over a machine type takes three arguments of that type, and its conditions relate an argument to an argument or a literal.
A path with a flag takes two integers or two arguments of a machine type, and a truth value that it holds in the condition 'flag' alone.
-}
type Function :: Type
data Function = Calculating Calculation | Scaling Number | Walking Form Path | Ranging Domain Form Path | Flagging (Maybe Domain) Form Path
    deriving stock (Show)

{- | The condition that the third argument of a path with a flag holds.
The program writes the condition as the argument alone, and the plugin reads a variable of the type @Bool@ as an inequality with 0.
-}
flag :: Predicate
flag = Relate Unequal (Slot 2) (Literal 0)

-- | The machine type of the arguments of a path: @Int@, @Word@, or @Char@.
type Domain :: Type
data Domain = Signed | Unsigned | Lettered
    deriving stock (Bounded, Enum, Show)

-- | The types that a path with a flag compares: the integers and each machine type.
comparable :: [Maybe Domain]
comparable = Nothing : map Just [minBound .. maxBound]

{- | The value that an argument of this type holds for an integer of a call, on a platform of 64 bits.
A word wraps the integer, and a character has the integer plus 2 as its code, since no character has a negative code.
-}
placed :: Domain -> Integer -> Integer
placed domain value = case domain of
    Signed -> value
    Unsigned -> value `mod` 2 ^ (64 :: Int)
    Lettered -> value + 2

-- | How a program writes the branches of a path: as conditionals, as matches on the two truth values, as the guards of the function, or as those of a multi-way @if@.
type Form :: Type
data Form = Conditional | Matched | Guarded | Gated
    deriving stock (Bounded, Enum, Eq, Show)

{- | The path that the plugin reads from a function in this form.
The guards of a function or a multi-way @if@ end at the failure of the last guard, which the plugin reads as a false condition below the guard @otherwise@.
A path without a branch at its root has no guard, so its function holds an expression alone.
-}
route :: Form -> Path -> Path
route form path = case path of
    Branch test yes no | form `elem` [Guarded, Gated] -> Branch test yes (rest no)
    _ -> path
  where
    rest :: Path -> Path
    rest no = case no of
        Branch test yes further -> Branch test yes (rest further)
        _ -> Branch (Truth True) no (Tested (Truth False))

-- | The arguments of each call of a function over the integers: four values or a failure for each slot, with at most one failure.
integerArguments :: [[Maybe Integer]]
integerArguments = [choice | choice <- traverse (const (Nothing : map Just [-1 .. 2])) [0 :: Int .. 2], length (filter isNothing choice) <= 1]

-- | The lines that the program of these functions prints: the result of each function for each choice of arguments.
functionLines :: [Function] -> [String]
functionLines functions = [line function (choice !!) | function <- functions, choice <- integerArguments]
  where
    line :: Function -> (Int -> Maybe Integer) -> String
    line function inputs = case function of
        Calculating calculation -> either show (either show show) (calculated calculation inputs)
        Scaling number -> either show show (quantity inputs number)
        Walking form path -> either show (\(taken, mark) -> if mark == "u" then either show show (quantity (const Nothing) (ending taken)) else mark) (destination (route form path) inputs)
        Ranging domain form path -> line (Walking form path) (fmap (placed domain) . inputs)
        Flagging domain form path -> line (Walking form path) (\slot -> (if slot == 2 then toInteger . fromEnum . (> 0) else maybe id placed domain) <$> inputs slot)

{- | The sum at a closed end of a path, whose first literal encodes the branches that lead to the end.
A sum holds an operator, so a mutant can change the end, and no such mutant keeps the value of the sum.
-}
ending :: [Int] -> Number
ending taken = Plus (Literal (foldl (\code index -> 10 * code + toInteger index + 1) 0 taken)) (Literal 1)

-- | A number with two negations.
negated :: Number
negated = Minus (Literal 0) (Plus (Slot 1) (Minus (Literal 0) (Literal 2)))

-- | A path whose first condition is a conjunction, with a second condition below it and an order beside it.
forked :: Path
forked = Branch (Both (Relate Less (Slot 0) (Slot 1)) (Relate Unequal (Slot 1) (Slot 2))) (Branch (Relate AtLeast (Slot 2) (Literal 1)) Kept Kept) (Ordered (Slot 0) (Slot 2) Kept Kept Kept)

-- | The line that a written program holds for the equation of each of these functions.
equations :: [Function] -> IO [Text]
equations functions = withWorkspace $ \workspace -> do
    _ <- writtenFunctions workspace functions
    source <- ByteString.readFile (workspaceRoot workspace </> "Main.hs")
    pure [line | line <- Text.lines (decodeUtf8Lenient source), "function" `Text.isPrefixOf` line, " a b c" `Text.isInfixOf` line]

-- | Writes the program of these functions into the workspace and gives it with its one module.
writtenFunctions :: Workspace -> [Function] -> IO Program
writtenFunctions workspace functions = do
    writeFile (workspaceRoot workspace </> "Main.hs") . unlines $
        ["{-# LANGUAGE MultiWayIf #-}", "module Main (main) where", "import Control.Exception (ErrorCall (ErrorCall), evaluate, try)"]
            <> concat [[name <> " :: " <> concatMap (<> " -> ") (argumentTypes function) <> result function, name <> " a b c" <> body function] | (name, function) <- zip names functions]
            <> [ "main :: IO ()"
               , "main = mapM_ observe [shown (pick 0 x) (pick 1 y) (pick 2 z) | shown <- [" <> intercalate ", " ["\\a b c -> show (" <> name <> concatMap (passed function) ['a', 'b', 'c'] <> ")" | (name, function) <- zip names functions] <> "], (x, y, z) <- " <> show [(x, y, z) | [x, y, z] <- integerArguments] <> "]"
               , "  where"
               , "    observe line = try (evaluate line) >>= putStrLn . either (\\(ErrorCall slot) -> slot) id"
               , "    pick :: Int -> Maybe Integer -> Integer"
               , "    pick slot = maybe (error (show slot)) id"
               ]
    pure (Program (workspaceRoot workspace) ["Main.hs"] (functionLines functions))
  where
    names = ["function" <> show index | index <- [0 :: Int ..]]
    result :: Function -> String
    result function = case function of
        Calculating Compare{} -> "Bool"
        Walking _ path | tested path -> "Bool"
        Ranging _ _ path | tested path -> "Bool"
        Flagging _ _ path | tested path -> "Bool"
        _ -> "Integer"
    tested path = case path of
        Tested _ -> True
        Branch _ yes _ -> tested yes
        Ordered _ _ lower _ _ -> tested lower
        _ -> False
    argumentTypes :: Function -> [String]
    argumentTypes function = case function of
        Ranging domain _ _ -> replicate 3 (typeName domain)
        Flagging domain _ _ -> replicate 2 (maybe "Integer" typeName domain) <> ["Bool"]
        _ -> replicate 3 "Integer"
    typeName :: Domain -> String
    typeName domain = ["Int", "Word", "Char"] !! fromEnum domain
    passed function variable = case function of
        Flagging{} | variable == 'c' -> " (c > 0)"
        Flagging (Just domain) _ _ -> converted domain variable
        Ranging domain _ _ -> converted domain variable
        _ -> [' ', variable]
    converted domain variable = case domain of
        Lettered -> " (toEnum (fromInteger " <> [variable] <> " + 2))"
        _ -> " (fromInteger " <> [variable] <> ")"
    body function = case function of
        Calculating (Quantity number) -> " = " <> numeral number
        Calculating (Compare relation left right) -> " = " <> condition numeral (Relate relation left right)
        Scaling number -> " = " <> numeral number
        Walking form path -> shaped numeral form path
        Ranging domain form path -> shaped (operand domain) form path
        Flagging domain form path ->
            let spelled = maybe numeral operand domain
             in Text.unpack (Text.replace (Text.pack (condition spelled flag)) "c" (Text.pack (shaped spelled form path)))
    shaped spelled form path = case (form, path) of
        (Guarded, Branch{}) -> guards spelled " = " [] path
        (Gated, Branch{}) -> " = if" <> guards spelled " -> " [] path
        _ -> " = " <> walk spelled form [] path
    operand domain number = case (domain, number) of
        (Lettered, Literal value) -> "'\\" <> show value <> "'"
        (_, Literal value) | even value -> show (value + 2 ^ (64 :: Int))
        _ -> numeral number
    guards spelled mark taken path = case path of
        Branch test yes no -> " | " <> intercalate ", " (map (condition spelled) (conjuncts test)) <> mark <> walk spelled Guarded (taken <> [0]) yes <> guards spelled mark (taken <> [1]) no
        _ -> " | otherwise" <> mark <> walk spelled Guarded (taken <> [0]) path
    conjuncts predicate = case predicate of
        Both left right -> conjuncts left <> [right]
        _ -> [predicate]
    numeral number = case number of
        Slot index -> [toEnum (fromEnum 'a' + index)]
        Literal value -> show value
        Plus left right -> "(" <> numeral left <> " + " <> numeral right <> ")"
        Minus (Literal 0) inner -> "(-" <> numeral inner <> ")"
        Minus left right -> "(" <> numeral left <> " - " <> numeral right <> ")"
    condition spelled predicate = case predicate of
        Truth value -> show value
        Relate relation left right -> "(" <> spelled left <> " " <> (["<", "<=", ">", ">=", "==", "/="] !! fromEnum relation) <> " " <> spelled right <> ")"
        Complement inner -> "not (" <> condition spelled inner <> ")"
        Both left right -> "(" <> condition spelled left <> " && " <> condition spelled right <> ")"
        OneOf left right -> "(" <> condition spelled left <> " || " <> condition spelled right <> ")"
    walk spelled form taken path = case path of
        Tested predicate -> condition spelled predicate
        Branch test yes no
            | Matched <- form -> "case " <> condition spelled test <> " of { " <> intercalate "; " ((if even (length taken) then id else reverse) ["True -> " <> below 0 yes, "False -> " <> below 1 no]) <> " }"
            | otherwise -> "if " <> condition spelled test <> " then " <> below 0 yes <> " else " <> below 1 no
        Ordered left right lower equal upper -> "case compare " <> spelled left <> " " <> spelled right <> " of { " <> intercalate "; " (turned ["LT -> " <> below 0 lower, "EQ -> " <> below 1 equal, "GT -> " <> below 2 upper]) <> " }"
        _ -> numeral (ending taken)
      where
        below index = walk spelled form (taken <> [index])
        turned :: [String] -> [String]
        turned arms = uncurry (flip (<>)) (splitAt ((length taken + 1) `mod` 3) arms)
