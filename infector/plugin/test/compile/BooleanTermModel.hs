{-# LANGUAGE DerivingStrategies #-}

{- | A model of the Boolean terms of the proof notation: their generator and a reference evaluator.
The evaluator shares no code with the extracted kernel or with the modules that map GHC syntax to terms.
-}
module BooleanTermModel (Term (..), Outcome (..), notation, slotsOf, outcome, agree, genTerm, genPair) where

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
