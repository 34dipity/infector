{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The built-in replacements and closed Prelude expressions that distinguish them.
module Infector.Protocol.OperatorCatalog (OperatorFamily (..), familyName, usesComparisonOperand, PreludeBinding (..), OperatorSwap (..), familySwaps, swapForPatch, exampleFor) where

import Data.Kind (Type)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text

-- | Every operator of the catalog, in catalog order: a group of built-in mutations that share an operator identifier.
type OperatorFamily :: Type
data OperatorFamily = ConditionNegation | EnumerationConstructor | Arithmetic | ComparisonBoundary | ComparisonNegation | BooleanConnective | FoldMonoid | ListSlice | IntegralDivision | BooleanConstant | Extremum
    deriving stock (Bounded, Enum, Eq)

-- | The operator identifier that manifests and reports use for the family.
familyName :: OperatorFamily -> Text
familyName family = case family of
    ConditionNegation -> "condition-negation"
    EnumerationConstructor -> "enumeration-constructor"
    Arithmetic -> "arithmetic-operator"
    ComparisonBoundary -> "comparison-boundary"
    ComparisonNegation -> "comparison-negation"
    BooleanConnective -> "boolean-connective"
    FoldMonoid -> "fold-monoid"
    ListSlice -> "list-slice"
    IntegralDivision -> "integral-division"
    BooleanConstant -> "boolean-constant"
    Extremum -> "extremum"

-- | Both comparison families can show their edit at a verified source literal.
usesComparisonOperand :: Text -> Bool
usesComparisonOperand operator = operator == familyName ComparisonBoundary || operator == familyName ComparisonNegation

-- | The class or group that supplies both Prelude bindings of a swap.
type PreludeBinding :: Type
data PreludeBinding = NumMethod | EqMethod | OrdMethod | BooleanFunction | FoldableFunction | ListFunction | IntegralMethod | BooleanConstructor | BoundedMethod

-- | One direction of a replacement between two Prelude bindings.
type OperatorSwap :: Type
data OperatorSwap = OperatorSwap
    { swapBinding :: PreludeBinding
    -- ^ The class or group that supplies both bindings.
    , swapVariant :: Text
    -- ^ The variant identifier that distinguishes the direction of the replacement.
    , swapOriginal :: Text
    -- ^ The original Prelude name without qualification or delimiters.
    , swapReplacement :: Text
    -- ^ The replacement Prelude name without qualification or delimiters.
    , swapExample :: Text
    -- ^ A GHCi expression that pairs the original result with the replacement result.
    }

{- | Both directions of every replacement between Prelude bindings in the family.
A family that takes its replacements from the inspected module has none.
-}
familySwaps :: OperatorFamily -> [OperatorSwap]
familySwaps family = case family of
    ConditionNegation -> []
    EnumerationConstructor -> []
    Arithmetic -> swaps NumMethod ("plus", "+") ("minus", "-") (infixAt "(2 :: Int)" "1")
    ComparisonBoundary ->
        swaps OrdMethod ("less", "<") ("less-equal", "<=") boundary
            <> swaps OrdMethod ("greater", ">") ("greater-equal", ">=") boundary
    ComparisonNegation ->
        swaps OrdMethod ("less", "<") ("greater-equal", ">=") boundary
            <> swaps OrdMethod ("greater", ">") ("less-equal", "<=") boundary
            <> swaps EqMethod ("equal", "==") ("not-equal", "/=") boundary
    BooleanConnective -> swaps BooleanFunction ("and", "&&") ("or", "||") (infixAt "False" "True")
    FoldMonoid ->
        swaps FoldableFunction ("all", "all") ("any", "any") (<> " id ([] :: [Bool])")
            <> swaps FoldableFunction ("and", "and") ("or", "or") (<> " []")
            <> swaps FoldableFunction ("sum", "sum") ("product", "product") (<> " ([] :: [Int])")
    ListSlice ->
        swaps ListFunction ("take", "take") ("drop", "drop") (<> " 1 [1,2,3 :: Int]")
            <> swaps ListFunction ("take-while", "takeWhile") ("drop-while", "dropWhile") (<> " even [2,4,3,6 :: Int]")
    IntegralDivision ->
        swaps IntegralMethod ("div", "div") ("mod", "mod") signedDivision
            <> swaps IntegralMethod ("quot", "quot") ("rem", "rem") signedDivision
    BooleanConstant -> swaps BooleanConstructor ("true", "True") ("false", "False") id
    Extremum ->
        swaps OrdMethod ("min", "min") ("max", "max") (<> " (2 :: Int) 7")
            <> swaps FoldableFunction ("minimum", "minimum") ("maximum", "maximum") (<> " [2,-4,7 :: Int]")
            <> swaps BoundedMethod ("min-bound", "minBound") ("max-bound", "maxBound") (<> " :: Ordering")
  where
    signedDivision :: Text -> Text
    signedDivision = (<> " (-7 :: Int) 3")

    boundary :: Text -> Text
    boundary = infixAt "(18 :: Int)" "18"
    infixAt :: Text -> Text -> Text -> Text
    infixAt left right operator = left <> " " <> operator <> " " <> right
    swaps :: PreludeBinding -> (Text, Text) -> (Text, Text) -> (Text -> Text) -> [OperatorSwap]
    swaps binding first second apply = [direction first second, direction second first]
      where
        direction (originalName, original) (replacementName, replacement) =
            OperatorSwap binding (originalName <> "-to-" <> replacementName) original replacement ("(" <> apply original <> ", " <> apply replacement <> ")")

-- | Match a verified source edit while preserving the qualification and delimiters on both sides.
swapForPatch :: Text -> Text -> Text -> Text -> Maybe OperatorSwap
swapForPatch operator variant original replacement =
    listToMaybe
        [ entry
        | family <- [minBound .. maxBound]
        , familyName family == operator
        , entry <- familySwaps family
        , swapVariant entry == variant
        , (prefix, rest) <- Text.breakOnAll (swapOriginal entry) original
        , prefix <> swapReplacement entry <> Text.drop (Text.length (swapOriginal entry)) rest == replacement
        ]

-- | Return the GHCi example when the operator, variant, and source edit match a catalog entry.
exampleFor :: Text -> Text -> Text -> Text -> Maybe Text
exampleFor operator variant original replacement = swapExample <$> swapForPatch operator variant original replacement
