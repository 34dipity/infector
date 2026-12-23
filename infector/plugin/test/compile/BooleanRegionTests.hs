{-# LANGUAGE OverloadedStrings #-}

{- | The projection of typed Boolean expressions onto proof terms, on programs that a generator writes.
Each program holds one function of three Boolean arguments for each term, and it prints each function's result for a fixed list of arguments.
An argument is true, is false, or fails with its slot, and at most one argument of a call fails, so that GHC's order of evaluation can't change which failure a call shows.
-}
module BooleanRegionTests (booleanRegionTests) where

import BooleanTermModel (Outcome (Failed, Value), Term (And, Constant, If, Input, Not, Or), genPair, genTerm, notation, outcome)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.List (intercalate, nub)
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
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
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
            proofInputs "\"original\": \"+\"\n\"proofs\": [\n \"id\": \"0a\",\n  \"original\": \"&21\",\n  \"original\": \"@?0uv\"\n" @?= [("0a", "&21"), ("0a", "@?0uv")]
            renamed "&21|12" @?= "&01|10"
        , testProperty "gives each certified mutant a term of its function and the lines of the original" (projection harness)
        ]

{- | The plugin's proof inputs for a generated program, whose last function always has a certified mutant.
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
    let terms = generated <> [And (Input 0) (Input 0)]
    (inputs, runs) <- evalIO . withWorkspace $ \workspace -> do
        program <- written workspace terms
        (result, _) <- buildInstrumented harness workspace optimisation program ["Main.hs"]
        inputs <- proofInputs <$> (ByteString.readFile . (<> manifestSuffix) =<< interfaceOf result "Main")
        runs <- traverse (runProgram workspace . activeEnvironment . Text.unpack) (nub (map fst inputs))
        pure (inputs, runs)
    annotateShow inputs
    cover 50 "more certified mutants than the one of the last function" (length (nub (map fst inputs)) > 1)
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

-- | A term that repeats a subterm so that a swap of its connective or a negation of its condition keeps its outcomes.
repeating :: Gen Term
repeating = do
    inner <- Gen.resize 8 (genTerm 3)
    test <- Gen.resize 8 (genTerm 3)
    Gen.element [And inner inner, Or inner inner, If test inner inner, Not (Or inner inner), And test (Or inner inner)]

-- | The id of the mutant and the original term of each proof input that the manifest lists.
proofInputs :: ByteString -> [(Text, Text)]
proofInputs manifest = pairs "" (drop 1 (dropWhile (not . Text.isInfixOf "\"proofs\"") (Text.lines (decodeUtf8Lenient manifest))))
  where
    pairs :: Text -> [Text] -> [(Text, Text)]
    pairs _ [] = []
    pairs mutant (line : rest)
        | Just value <- member "id" line = pairs value rest
        | Just value <- member "original" line = (mutant, value) : pairs mutant rest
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

-- | Writes the program of these terms into the workspace and gives it with its one module.
written :: Workspace -> [Term] -> IO Program
written workspace terms = do
    writeFile (workspaceRoot workspace </> "Main.hs") . unlines $
        ["module Main (main) where", "import Control.Exception (ErrorCall (ErrorCall), evaluate, try)"]
            <> concat [[name <> " :: Bool -> Bool -> Bool -> Bool", name <> " a b c = " <> expression term] | (name, term) <- zip names terms]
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
    expression term = case term of
        Constant value -> show value
        Input slot -> [toEnum (fromEnum 'a' + slot)]
        Not inner -> "not (" <> expression inner <> ")"
        And left right -> "(" <> expression left <> " && " <> expression right <> ")"
        Or left right -> "(" <> expression left <> " || " <> expression right <> ")"
        If test yes no -> "(if " <> expression test <> " then " <> expression yes <> " else " <> expression no <> ")"
