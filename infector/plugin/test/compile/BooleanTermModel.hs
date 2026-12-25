{-# LANGUAGE DerivingStrategies #-}

{- | A model of the terms of the proof notations: their generators and their reference evaluators.
No evaluator shares code with the extracted kernel or with the modules that map GHC syntax to terms.
-}
module BooleanTermModel (Term (..), Outcome (..), notation, slotsOf, outcome, agree, genTerm, genPair, Number (..), scalarNotation, tokens, literalsOf, quantity, agreeOn, genNumberPair, literalBound, Relation (..), otherDirection, boundariesApart, Calculation (..), integerNotation, calculated, genCalculationPair, Predicate (..), Path (..), pathNotation, destination, genPathPair) where

import Control.Monad (join)
import Data.Bifunctor (first)
import Data.Kind (Type)
import Data.List (nub)
import Data.Maybe (fromMaybe)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

-- | A term whose inputs are the slots from 0 to 7.
type Term :: Type
data Term = Constant Bool | Input Int | Not Term | And Term Term | Or Term Term | If Term Term Term
    deriving stock (Eq, Show)

-- | The term in the prefix notation of the proof inputs, which has one character for each node.
notation :: Term -> String
notation term = case term of
    Constant value -> if value then "t" else "f"
    Input slot -> show slot
    Not inner -> '!' : notation inner
    And left right -> '&' : notation left <> notation right
    Or left right -> '|' : notation left <> notation right
    If test yes no -> '?' : notation test <> notation yes <> notation no

-- | The slots of the term in the order of their first occurrence in the notation.
slotsOf :: Term -> [Int]
slotsOf term = nub [read [character] | character <- notation term, character `elem` ['0' .. '7']]

-- | What the reference evaluator gives: a value, or the slot of the input whose failure it met first.
type Outcome :: Type
data Outcome = Value Bool | Failed Int
    deriving stock (Eq, Show)

-- | Reads the term as Haskell reads the expression: from the left, and no further than the result needs.
outcome :: (Int -> Outcome) -> Term -> Outcome
outcome inputs term = case term of
    Constant value -> Value value
    Input slot -> inputs slot
    Not inner -> demand inner (Value . not)
    And left right -> demand left (\value -> if value then outcome inputs right else Value False)
    Or left right -> demand left (\value -> if value then Value True else outcome inputs right)
    If test yes no -> demand test (\value -> outcome inputs (if value then yes else no))
  where
    demand :: Term -> (Bool -> Outcome) -> Outcome
    demand inner continue = case outcome inputs inner of
        Value value -> continue value
        failed -> failed

-- | Whether both terms have the same outcome whenever each of their slots is true, is false, or fails.
agree :: Term -> Term -> Bool
agree left right = and [outcome (given assignment) left == outcome (given assignment) right | assignment <- traverse options slots]
  where
    slots = nub (slotsOf left <> slotsOf right)
    options slot = [(slot, Value True), (slot, Value False), (slot, Failed slot)]
    given assignment slot = fromMaybe (Failed slot) (lookup slot assignment)

-- | A term over the first slots, whose size follows the size of the generator.
genTerm :: Int -> Gen Term
genTerm slots =
    Gen.recursive
        Gen.choice
        [Constant <$> Gen.bool, Input <$> Gen.int (Range.constant 0 (slots - 1))]
        [Gen.subterm term Not, Gen.subterm2 term term And, Gen.subterm2 term term Or, Gen.subterm3 term term term If]
  where
    term = genTerm slots

-- | A term with itself, with a rewriting of itself that may keep or change its outcomes, or with another term.
genPair :: Int -> Gen (Term, Term)
genPair slots = do
    left <- genTerm slots
    right <- Gen.choice [pure left, rewriting left, rewriting left >>= rewriting, genTerm slots]
    pure (left, right)

-- | The term with one law or one change applied at its root or below it.
rewriting :: Term -> Gen Term
rewriting term = Gen.choice (below <> [pure (Not (Not term)), pure (And term (Constant True)), pure (Or term term), pure (If term (Constant True) (Constant False))])
  where
    below = case term of
        Not inner -> [Not <$> rewriting inner]
        And left right -> [And left <$> rewriting right, pure (Or left right), pure (And right left)]
        Or left right -> [(`Or` right) <$> rewriting left, pure (And left right), pure (Not (And (Not left) (Not right)))]
        If test yes no -> [pure (If (Not test) no yes), If test yes <$> rewriting no, pure (If test no yes)]
        _ -> []

{- | A number of the numeric notations, whose inputs are the slots from 0 to 7.
The integer notation writes every slot as its one argument.
-}
type Number :: Type
data Number = Slot Int | Literal Integer | Plus Number Number | Minus Number Number
    deriving stock (Eq, Show)

-- | The number in prefix notation, with each slot as the function writes it and each literal in brackets.
numberNotation :: (Int -> String) -> Number -> String
numberNotation slot number = case number of
    Slot index -> slot index
    Literal value -> "[" <> show value <> "]"
    Plus left right -> '+' : numberNotation slot left <> numberNotation slot right
    Minus left right -> '-' : numberNotation slot left <> numberNotation slot right

-- | The number in the scalar notation with its prefix.
scalarNotation :: Number -> String
scalarNotation = ('~' :) . numberNotation show

-- | How many tokens follow the prefix of a notation, where a literal in brackets is one token.
tokens :: String -> Int
tokens = count . drop 1
  where
    count :: String -> Int
    count text = case text of
        [] -> 0
        '[' : rest -> 1 + count (drop 1 (dropWhile (/= ']') rest))
        _ : rest -> 1 + count rest

-- | The literals of a notation in the order of their tokens.
literalsOf :: String -> [Integer]
literalsOf text = case dropWhile (/= '[') text of
    [] -> []
    _ : rest -> read (takeWhile (/= ']') rest) : literalsOf (dropWhile (/= ']') rest)

-- | The value of the number, or the slot of the input whose failure a reading from the left meets first.
quantity :: (Int -> Maybe Integer) -> Number -> Either Int Integer
quantity inputs number = case number of
    Slot index -> maybe (Left index) Right (inputs index)
    Literal value -> Right value
    Plus left right -> (+) <$> quantity inputs left <*> quantity inputs right
    Minus left right -> (-) <$> quantity inputs left <*> quantity inputs right

-- | Whether both readings give the same result whenever each of the slots holds one of the values or fails.
agreeOn :: (Eq result) => [Integer] -> [Int] -> ((Int -> Maybe Integer) -> result) -> ((Int -> Maybe Integer) -> result) -> Bool
agreeOn values slots left right = and [left (given assignment) == right (given assignment) | assignment <- traverse options slots]
  where
    options :: Int -> [(Int, Maybe Integer)]
    options slot = [(slot, value) | value <- Nothing : map Just values]
    given :: [(Int, Maybe Integer)] -> Int -> Maybe Integer
    given assignment slot = join (lookup slot assignment)

-- | The largest absolute value of a literal that the generators write.
literalBound :: Integer
literalBound = 3

-- | A number over the first slots with small literals, whose size follows the size of the generator.
genNumber :: Int -> Gen Number
genNumber slots =
    Gen.recursive
        Gen.choice
        [Slot <$> Gen.int (Range.constant 0 (slots - 1)), Literal <$> Gen.integral (Range.constantFrom 0 (negate literalBound) literalBound)]
        [Gen.subterm2 number number Plus, Gen.subterm2 number number Minus]
  where
    number = genNumber slots

-- | A number with itself, with a rewriting of itself that may keep or change its value, or with another number.
genNumberPair :: Int -> Gen (Number, Number)
genNumberPair slots = do
    left <- genNumber slots
    right <- Gen.choice [pure left, rewrittenNumber left, rewrittenNumber left >>= rewrittenNumber, genNumber slots]
    pure (left, right)

-- | The number with one law or one change applied at its root or below it.
rewrittenNumber :: Number -> Gen Number
rewrittenNumber number = Gen.choice (below <> [pure (Plus number (Literal 0)), pure (Minus (Plus number number) number)])
  where
    below = case number of
        Plus left right -> [pure (Minus left right), pure (Plus right left), Plus left <$> rewrittenNumber right]
        Minus left right -> [pure (Plus left right), (`Minus` right) <$> rewrittenNumber left]
        _ -> []

-- | A relation between two numbers, which reads as Haskell's operator of the same meaning.
type Relation :: Type
data Relation = Less | AtMost | Greater | AtLeast | Equal | Unequal
    deriving stock (Bounded, Enum, Eq, Show)

-- | The character of the relation in the notations.
relationSymbol :: Relation -> Char
relationSymbol relation = case relation of
    Less -> '<'
    AtMost -> 'l'
    Greater -> '>'
    AtLeast -> 'g'
    Equal -> '='
    Unequal -> '/'

-- | The relation of order with its other boundary, strict for inclusive, and nothing for a relation of equality.
otherBoundary :: Relation -> Maybe Relation
otherBoundary relation = lookup relation [(Less, AtMost), (AtMost, Less), (Greater, AtLeast), (AtLeast, Greater)]

-- | The relations of order in the other direction, and none for a relation of equality.
otherDirection :: Relation -> [Relation]
otherDirection relation = concat [upper | relation `elem` lower] <> concat [lower | relation `elem` upper]
  where
    (lower, upper) = ([Less, AtMost], [Greater, AtLeast])

-- | Whether the two notations differ, and in nothing but the boundaries of their relations of order.
boundariesApart :: String -> String -> Bool
boundariesApart before after = before /= after && map strict before == map strict after
  where
    strict :: Char -> Char
    strict symbol = fromMaybe symbol (lookup symbol [('l', '<'), ('g', '>')])

-- | Whether the relation holds between two integers, by Haskell's own operator.
holds :: Relation -> Integer -> Integer -> Bool
holds relation = case relation of
    Less -> (<)
    AtMost -> (<=)
    Greater -> (>)
    AtLeast -> (>=)
    Equal -> (==)
    Unequal -> (/=)

-- | A term of the integer notation: a number, or a comparison of two numbers by one of the four relations of order.
type Calculation :: Type
data Calculation = Quantity Number | Compare Relation Number Number
    deriving stock (Eq, Show)

-- | The calculation in the integer notation with its prefix, where every slot is the one argument.
integerNotation :: Calculation -> String
integerNotation calculation =
    '#' : case calculation of
        Quantity number -> numberNotation (const "x") number
        Compare relation left right -> relationSymbol relation : concatMap (numberNotation (const "x")) [left, right]

-- | The result of the calculation, a truth value or a number, or the slot of the failure that the reading meets first.
calculated :: Calculation -> (Int -> Maybe Integer) -> Either Int (Either Bool Integer)
calculated calculation inputs = case calculation of
    Quantity number -> Right <$> quantity inputs number
    Compare relation left right -> fmap Left (holds relation <$> quantity inputs left <*> quantity inputs right)

{- | A calculation with itself, with one change, or with another calculation.
A change gives a comparison a relation of the other direction, its other boundary, or another right operand.
Four calculations in ten compare a number with itself, with its sum with 0, or with its sum with -1.
The first two have a difference of zero, where the strict relations of both directions agree, and the third has a difference that no argument makes zero, where both boundaries agree.
-}
genCalculationPair :: Gen (Calculation, Calculation)
genCalculationPair = do
    left <- calculation
    right <- Gen.frequency [(1, pure left), (5, changed left), (1, calculation)]
    pure (left, right)
  where
    orders :: Gen Relation
    orders = Gen.element [Less, AtMost, Greater, AtLeast]
    calculation :: Gen Calculation
    calculation = Gen.frequency [(3, Quantity <$> genNumber 1), (3, Compare <$> orders <*> genNumber 1 <*> genNumber 1), (4, beside)]
    beside :: Gen Calculation
    beside = genNumber 1 >>= \number -> Compare <$> orders <*> pure number <*> Gen.element [number, Plus number (Literal 0), Plus number (Literal (-1))]
    changed term = case term of
        Quantity number -> Quantity <$> rewrittenNumber number
        Compare relation left right -> Gen.frequency [(2, (\other -> Compare other left right) <$> Gen.element (otherDirection relation)), (2, pure (Compare (fromMaybe relation (otherBoundary relation)) left right)), (1, Compare relation left <$> rewrittenNumber right)]

-- | A condition of the guard path notation over the numbers of the scalar notation.
type Predicate :: Type
data Predicate = Truth Bool | Relate Relation Number Number | Complement Predicate | Both Predicate Predicate | OneOf Predicate Predicate
    deriving stock (Eq, Show)

{- | A term of the guard path notation.
A path ends at an expression that the notation leaves closed, kept or changed, or at the result of a condition.
-}
type Path :: Type
data Path = Kept | Changed | Tested Predicate | Branch Predicate Path Path | Ordered Number Number Path Path Path
    deriving stock (Eq, Show)

-- | The condition in the notation of the guard paths.
predicateNotation :: Predicate -> String
predicateNotation predicate = case predicate of
    Truth value -> if value then "t" else "f"
    Relate relation left right -> relationSymbol relation : concatMap (numberNotation show) [left, right]
    Complement inner -> '!' : predicateNotation inner
    Both left right -> '&' : concatMap predicateNotation [left, right]
    OneOf left right -> '|' : concatMap predicateNotation [left, right]

-- | The path in the guard path notation with its prefix.
pathNotation :: Path -> String
pathNotation = ('%' :) . walk
  where
    walk :: Path -> String
    walk path = case path of
        Kept -> "u"
        Changed -> "v"
        Tested predicate -> 'P' : predicateNotation predicate
        Branch test yes no -> '?' : predicateNotation test <> concatMap walk [yes, no]
        Ordered left right lower equal upper -> "Cc" <> concatMap (numberNotation show) [left, right] <> concatMap walk [lower, equal, upper]

-- | Whether the condition holds, read from the left and no further than the result needs.
truth :: (Int -> Maybe Integer) -> Predicate -> Either Int Bool
truth inputs predicate = case predicate of
    Truth value -> Right value
    Relate relation left right -> holds relation <$> quantity inputs left <*> quantity inputs right
    Complement inner -> not <$> truth inputs inner
    Both left right -> truth inputs left >>= \value -> if value then truth inputs right else Right False
    OneOf left right -> truth inputs left >>= \value -> if value then Right True else truth inputs right

{- | Where the path ends: the branches that the walk takes and the mark of its end.
A closed expression gives its mark, and a condition at the end gives its result.
-}
destination :: Path -> (Int -> Maybe Integer) -> Either Int ([Int], String)
destination path inputs = case path of
    Kept -> Right ([], "u")
    Changed -> Right ([], "v")
    Tested predicate -> (,) [] . show <$> truth inputs predicate
    Branch test yes no -> truth inputs test >>= \value -> if value then below 0 yes else below 1 no
    Ordered left right lower equal upper -> do
        order <- compare <$> quantity inputs left <*> quantity inputs right
        below (fromEnum order) ([lower, equal, upper] !! fromEnum order)
  where
    below :: Int -> Path -> Either Int ([Int], String)
    below index inner = first (index :) <$> destination inner inputs

{- | A path with itself, with a change of one condition, with the other boundary of one relation of order, or with another path.
Every condition relates the first slot to the second when the flag holds, and two small numbers over three slots otherwise.
Every closed end of one pair in two is a kept expression, so a changed condition moves such a pair between ends of one mark.
-}
genPathPair :: Bool -> Gen (Path, Path)
genPathPair single = do
    end <- Gen.element [pure Kept, Gen.frequency [(2, pure Kept), (1, pure Changed), (1, Tested <$> predicate)]]
    left <- path end
    right <- Gen.frequency [(1, pure left), (2, changedPath left), (3, edged left), (1, path end)]
    pure (left, right)
  where
    edged :: Path -> Gen Path
    edged whole = case boundaryChanges whole of
        [] -> changedPath whole
        changes -> Gen.element changes
    operands :: Gen (Number, Number)
    operands = if single then pure (Slot 0, Slot 1) else (,) <$> Gen.resize 3 (genNumber 3) <*> Gen.resize 3 (genNumber 3)
    relation, predicate :: Gen Predicate
    relation = (\kind (left, right) -> Relate kind left right) <$> Gen.enumBounded <*> operands
    predicate = Gen.recursive Gen.choice [Truth <$> Gen.bool, relation, relation] [Gen.subterm predicate Complement, Gen.subterm2 predicate predicate Both, Gen.subterm2 predicate predicate OneOf]
    path :: Gen Path -> Gen Path
    path end =
        Gen.recursive
            Gen.choice
            [end, end]
            [ Gen.subtermM2 (path end) (path end) (\yes no -> (\test -> Branch test yes no) <$> predicate)
            , Gen.subtermM3 (path end) (path end) (path end) (\lower equal upper -> (\(left, right) -> Ordered left right lower equal upper) <$> operands)
            ]

-- | The path with one of its conditions changed, or with its end changed when it holds no condition.
changedPath :: Path -> Gen Path
changedPath path = case path of
    Kept -> pure Changed
    Changed -> pure Kept
    Tested predicate -> Tested <$> changedPredicate predicate
    Branch test yes no -> Gen.frequency [(3, (\other -> Branch other yes no) <$> changedPredicate test), (1, (\other -> Branch test other no) <$> changedPath yes), (1, Branch test yes <$> changedPath no)]
    Ordered left right lower equal upper -> Gen.choice [(\other -> Ordered left right other equal upper) <$> changedPath lower, Ordered left right lower equal <$> changedPath upper]

-- | The condition with one law or one change applied at its root or below it.
changedPredicate :: Predicate -> Gen Predicate
changedPredicate predicate = Gen.choice (below <> [pure (Complement (Complement predicate)), pure (Both predicate predicate)])
  where
    below = case predicate of
        Truth value -> [pure (Truth (not value))]
        Relate _ left right -> [(\other -> Relate other left right) <$> Gen.enumBounded, Truth <$> Gen.bool]
        Complement inner -> [Complement <$> changedPredicate inner]
        Both left right -> [pure (OneOf left right), Both left <$> changedPredicate right]
        OneOf left right -> [pure (Both left right), (`OneOf` right) <$> changedPredicate left]

-- | The paths that differ from the path in the boundary of one relation of order.
boundaryChanges :: Path -> [Path]
boundaryChanges path = case path of
    Tested predicate -> Tested <$> within predicate
    Branch test yes no -> [Branch other yes no | other <- within test] <> [Branch test other no | other <- boundaryChanges yes] <> [Branch test yes other | other <- boundaryChanges no]
    Ordered left right lower equal upper -> [Ordered left right a b c | (a, b, c) <- [(other, equal, upper) | other <- boundaryChanges lower] <> [(lower, other, upper) | other <- boundaryChanges equal] <> [(lower, equal, other) | other <- boundaryChanges upper]]
    _ -> []
  where
    within :: Predicate -> [Predicate]
    within predicate = case predicate of
        Truth _ -> []
        Relate relation left right -> [Relate other left right | Just other <- [otherBoundary relation]]
        Complement inner -> Complement <$> within inner
        Both left right -> map (`Both` right) (within left) <> map (Both left) (within right)
        OneOf left right -> map (`OneOf` right) (within left) <> map (OneOf left) (within right)
