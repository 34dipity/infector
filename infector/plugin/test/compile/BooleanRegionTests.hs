{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The projection of typed expressions onto proof terms, on programs that a generator writes.
Each program holds one function of three arguments for each term, and it prints each function's result for a fixed list of arguments.
An argument holds a value or fails with its slot, and at most one argument of a call fails, so that GHC's order of evaluation can't change which failure a call shows.
The arguments are Boolean for the Boolean notation and integers for the numeric notations.
-}
module BooleanRegionTests (booleanRegionTests) where

import BooleanTermModel (Calculation (Compare, Quantity), Number (Literal, Minus, Plus, Slot), Outcome (Failed, Value), Path (Branch, Kept, Ordered, Tested), Predicate (Both, Complement, OneOf, Relate, Truth), Relation (AtLeast, AtMost, Equal, Greater, Less, Unequal), Term (And, Constant, If, Input, Not, Or), calculated, destination, genPair, genTerm, integerNotation, notation, outcome, pathNotation, quantity, scalarNotation)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit)
import Data.Foldable (for_)
import Data.Kind (Type)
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
import System.Exit (ExitCode)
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
                functions = [Calculating (Compare AtMost (Plus (Slot 0) (Slot 0)) (Literal 1)), Calculating (Quantity (Minus (Slot 0) (Literal 2))), Scaling (Minus (Plus (Slot 0) (Slot 1)) (Slot 2)), Walking order, Walking guarded, Scaling negated]
            observed <- withWorkspace $ \workspace -> do
                program <- writtenFunctions workspace functions
                buildPlain harness workspace O1 program
                runProgram workspace []
            observed @?= printing (functionLines functions)
        , testCase "writes the difference of 0 and a number as a negation and reads it as that difference" $ do
            equation <- equations [Scaling negated]
            equation @?= ["function0 a b c = (-(b + (-2)))"]
            take 1 (readings (Scaling negated)) @?= ["~-[0]+1-[0][2]"]
        , testCase "reads a guard path in each notation that can hold one of its parts" $ do
            let (path, ends) = splitAt 9 (readings (Walking (Branch (Relate Less (Slot 2) (Literal 12)) Kept Kept)))
            path @?= ["%?<2[12]uu", "?<2[12]uu", "%?<2[12]uu", "<2[12]", "#<x[12]", "~2", "#x", "~[12]", "#[12]"]
            ends @?= ["~+[1][1]", "#+[1][1]", "~[1]", "#[1]", "~[1]", "#[1]", "~+[2][1]", "#+[2][1]", "~[2]", "#[2]", "~[1]", "#[1]"]
            map canonical ["%?<2[12]uu", "~+2-1[12]"] @?= ["%?<0[BC]uu", "~+0-1[BC]"]
        , testCase "gives the notation of a whole function as its first reading" $
            concatMap (take 1 . readings) [Calculating (Quantity (Slot 0)), Scaling (Plus (Slot 1) (Literal 0)), Walking (Tested (Truth True)), Calculating (Compare Greater (Slot 0) (Literal 2)), Walking (Branch (Truth False) (Tested (Relate AtLeast (Slot 1) (Slot 2))) (Tested (Relate Less (Slot 0) (Slot 1)))), Walking (Ordered (Slot 0) (Slot 1) (Tested (Relate AtMost (Slot 0) (Slot 1))) (Tested (Truth False)) (Tested (Truth True)))] @?= ["#x", "~+1[0]", "%Pt", "#>x[2]", "%?fPg12P<01", "%Cc01Pl01PfPt"]
        , testCase "runs both mutants of a pair proof to the same lines, which the original doesn't print" $ do
            let functions = [Walking (Branch (Relate Less (Slot 0) (Slot 1)) Kept Kept)]
            (manifest, _, paired) <- certifiedRuns harness O1 (`writtenFunctions` functions)
            map snd (proofMembers "peer-replacement" manifest) @?= ["%?g01uu"]
            map (uncurry (==)) paired @?= [True]
            map ((== printing (functionLines functions)) . fst) paired @?= [False]
        , freeKindsTest
        , testProperty "gives each certified mutant over the integers a reading of its function and the lines of the original" (numericProjection harness)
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
    (manifest, runs, paired) <- evalIO (certifiedRuns harness optimisation (`written` terms))
    let inputs = proofMembers "original" manifest
    annotateShow inputs
    for_ paired (uncurry (===))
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

-- | What a run of a program gives: its exit code, its output, and its errors.
type Run :: Type
type Run = (ExitCode, String, String)

{- | The plugin's proof inputs for a generated program over the integers, whose last four functions always have a certified mutant.
Four free functions come before them in every program: a comparison, a number, a path that ends at conditions, and a path that ends at sums.
A program holds each of the four with probability 1, so no kind of free function depends on the draw of the eight programs.
The manifest holds the notation of each of those four functions.
The replacement of one input in the guard path notation holds a changed end, since a mutant of the sum at an end that no argument reaches keeps every result.
The original term of each input is a reading of a part of one function, up to the names of the slots.
The run with each certified mutant prints the lines that the reference evaluators give for the original functions.
The runs of both mutants of each pair proof print the same lines.
-}
numericProjection :: Harness -> Property
numericProjection harness = withTests 8 . withShrinks 0 . property $ do
    free <- forAll genFree
    decided <- forAll genDecided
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
    for_ originals $ \original -> assert (original `elem` map canonical (concatMap readings functions))
    runs === map (const (printing (functionLines functions))) runs

{- | Four functions with a mutant that the plugin certifies under the whole function.
The integer and the scalar notation have one function each, and the guard path notation has a path that ends at sums and a path that ends at conditions.
No integer makes twice a number equal to 1, so the inclusive comparison of both is the strict one.
A sum with 0 is the difference with 0, and the scalar function holds that sum over the negation of its first argument.
The lower branch of an order decides the inclusive form of that order.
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
        , Walking (Ordered left right (Branch (Relate AtMost left right) Kept Kept) rest Kept)
        , Walking (Ordered left right (Tested (Relate AtMost left right)) (Tested (Truth False)) (Tested (Truth True)))
        ]

-- | The kinds of the free functions of a program, which no draw changes.
freeKindsTest :: TestTree
freeKindsTest = testProperty "draws four free functions of fixed kinds for each program" . property $ do
    free <- forAll genFree
    map kind free === ["comparison", "number", "conditions", "sums"]
  where
    kind :: Function -> String
    kind function = case function of
        Calculating Compare{} -> "comparison"
        Walking path -> if 'P' `elem` pathNotation path then "conditions" else "sums"
        _ -> "number"

{- | Four free functions with literals up to 3: a comparison, a number, a path that ends at conditions, and a path that ends at sums.
The conditions of a path relate few operands so that one condition often decides another.
-}
genFree :: Gen [Function]
genFree = Gen.resize 6 (sequence [Calculating <$> comparison, Gen.choice [Calculating . Quantity <$> genNatural 1, Scaling <$> genNatural 3], Walking <$> genEnded (Tested <$> genCondition), Walking <$> genEnded (pure Kept)])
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
    Walking path -> concatMap pathReadings (paths path) <> concatMap numberReadings (ends [] path)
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

{- | A function of a program over the integers: a calculation over its first argument, a number, or a guard path.
Each function takes three integers, and a path ends either at sums of two literals alone or at conditions alone.
-}
type Function :: Type
data Function = Calculating Calculation | Scaling Number | Walking Path
    deriving stock (Show)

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
        Walking path -> either show (\(taken, mark) -> if mark == "u" then either show show (quantity (const Nothing) (ending taken)) else mark) (destination path inputs)

{- | The sum at a closed end of a path, whose first literal encodes the branches that lead to the end.
A sum holds an operator, so a mutant can change the end, and no such mutant keeps the value of the sum.
-}
ending :: [Int] -> Number
ending taken = Plus (Literal (foldl (\code index -> 10 * code + toInteger index + 1) 0 taken)) (Literal 1)

-- | A number with two negations.
negated :: Number
negated = Minus (Literal 0) (Plus (Slot 1) (Minus (Literal 0) (Literal 2)))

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
        ["module Main (main) where", "import Control.Exception (ErrorCall (ErrorCall), evaluate, try)"]
            <> concat [[name <> " :: Integer -> Integer -> Integer -> " <> result function, name <> " a b c = " <> body function] | (name, function) <- zip names functions]
            <> [ "main :: IO ()"
               , "main = mapM_ observe [shown (pick 0 x) (pick 1 y) (pick 2 z) | shown <- [" <> intercalate ", " ["\\a b c -> show (" <> name <> " a b c)" | name <- take (length functions) names] <> "], (x, y, z) <- " <> show [(x, y, z) | [x, y, z] <- integerArguments] <> "]"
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
        Walking path | tested path -> "Bool"
        _ -> "Integer"
    tested path = case path of
        Tested _ -> True
        Branch _ yes _ -> tested yes
        Ordered _ _ lower _ _ -> tested lower
        _ -> False
    body function = case function of
        Calculating (Quantity number) -> numeral number
        Calculating (Compare relation left right) -> condition (Relate relation left right)
        Scaling number -> numeral number
        Walking path -> walk [] path
    numeral number = case number of
        Slot index -> [toEnum (fromEnum 'a' + index)]
        Literal value -> show value
        Plus left right -> "(" <> numeral left <> " + " <> numeral right <> ")"
        Minus (Literal 0) inner -> "(-" <> numeral inner <> ")"
        Minus left right -> "(" <> numeral left <> " - " <> numeral right <> ")"
    condition predicate = case predicate of
        Truth value -> show value
        Relate relation left right -> "(" <> numeral left <> " " <> (["<", "<=", ">", ">=", "==", "/="] !! fromEnum relation) <> " " <> numeral right <> ")"
        Complement inner -> "not (" <> condition inner <> ")"
        Both left right -> "(" <> condition left <> " && " <> condition right <> ")"
        OneOf left right -> "(" <> condition left <> " || " <> condition right <> ")"
    walk taken path = case path of
        Tested predicate -> condition predicate
        Branch test yes no -> "if " <> condition test <> " then " <> walk (taken <> [0]) yes <> " else " <> walk (taken <> [1]) no
        Ordered left right lower equal upper -> "case compare " <> numeral left <> " " <> numeral right <> " of { LT -> " <> walk (taken <> [0]) lower <> "; EQ -> " <> walk (taken <> [1]) equal <> "; GT -> " <> walk (taken <> [2]) upper <> " }"
        _ -> numeral (ending taken)
