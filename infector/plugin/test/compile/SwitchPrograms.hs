{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The fixture programs below @fixtures/switch@, the lines that each prints, and the plus and minus signs in their sources.
Each position comes from the span that GHC 9.14.1 reported for the occurrence in its dump of the parsed syntax tree.
Each printed line comes from arithmetic by hand, and the baseline tests check the lines that a program prints without the plugin.
-}
module SwitchPrograms (
    Program (..),
    forms,
    activation,
    rejections,
    notCandidates,
    uncovered,
    multiWayIf,
    booleanFixity,
    unrepresentable,
    traced,
    laziness,
    absorbed,
    collision,
    literate,
    preprocessed,
    positions,
    scope,
    listedSite,
    outOfScopePluses,
    orderPluses,
    hiddenPlusMinus,
    shadowing,
    negation,
    negationSites,
    negationPluses,
    displacedSectionPlus,
    spacedSite,
    validation,
    differenceSite,
    validationPluses,
    negateCatalog,
    divideCatalog,
    conversionCatalog,
    untouchedSite,
    shadowedPluses,
    nestedPlus,
    plusArgumentMinus,
    mutualPlus,
    earlySite,
    movedPlus,
    keptSite,
    preprocessedPluses,
    Variant (..),
    Occurrence (..),
    operatorAt,
    Site (..),
    formSites,
    formBoundaries,
    formGuardRefusal,
    uncoveredGuardRefusals,
    methodGuardRefusal,
    tracedCondition,
    tracedBoundary,
    tracedOpposite,
    uncoveredModuleSites,
    methodSites,
    monomorphicSite,
    lexicalSectionSite,
    inlinedSite,
    activationSites,
    rejectionSites,
    nonCandidateSites,
    uncoveredSite,
    uncoveredPluses,
    zeroLineNeighbours,
    tracedTaken,
    tracedBranch,
    tracedRepeated,
    untakenBranchPlus,
    neverCalledMinus,
    untakenBranchSite,
    neverCalledSite,
    ignoringSite,
    dividedSite,
    absorbedSite,
    rightSectionPlus,
    beyondFilePlus,
    shiftedPlus,
    afterPragmaPlus,
    ownPlus,
    outsidePlus,
    outsideSite,
    rejectedCandidates,
    ExpectedModule (..),
    SweptProgram (..),
    sweptPrograms,
    namedOccurrences,
    activeLines,
    mutantRecord,
    rejectedCandidate,
    occurrenceSpan,
    mutantIdFor,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Builtin.Names (gHC_INTERNAL_NUM, gHC_INTERNAL_REAL)
import GHC.Types.Name.Occurrence (mkVarOcc)
import Infector.Ghc.Catalog (Catalog (catalogOperator, catalogVariants), CatalogName (catalogOccurrence), CatalogVariant (CatalogVariant, variantId, variantOriginal, variantReplacement), arithmeticCatalog, variable)
import Infector.Protocol.Manifest (
    MutantRecord (MutantRecord, mutantBoundaryOperand, mutantDeclarationPath, mutantOccurrences, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantVariant),
    RejectedCandidate (RejectedCandidate, candidateDetail, candidateOperator, candidateOriginal, candidateReason, candidateReplacement, candidateSpan, candidateVariant),
    RejectionReason (CoreLint, OtherFile, PatternMatchCoverage, ReplacementNotInScope, ReplacementReadsDifferently, ReplacementShadowed, SpanTextMismatch, TypeMismatch),
 )
import Infector.Protocol.MutantIdentity (
    MutantKey (MutantKey, keyOperator, keyOriginal, keyPath, keyReplacement, keySpan, keyVariant),
    OperatorId,
    SourceSpan,
    mutantIdOf,
    parseOperatorId,
    parseSourcePath,
    renderMutantId,
    sourceSpan,
 )
import Test.Tasty.HUnit (assertFailure)

-- | A fixture program: its directory, the files of its modules, and the lines that it prints without an active mutant.
type Program :: Type
data Program = Program
    { programDirectory :: FilePath
    -- ^ The directory, relative to the plugin package directory or absolute, which is also the root of every session that compiles the program.
    , programModules :: [FilePath]
    -- ^ The file of each module, relative to the directory, @Main.hs@ among them.
    , programBaseline :: [String]
    }

forms :: Program
forms =
    Program
        { programDirectory = "fixtures/switch/forms"
        , programModules = ["Forms.hs", "LexicalSection.hs", "Main.hs", "Monomorphic.hs"]
        , programBaseline =
            [ "top-level function: 5"
            , "top-level variable: 42"
            , "guard: big"
            , "where binding: 8"
            , "let binding: 6"
            , "nested bindings: 8"
            , "function application: 7"
            , "infix operand: True"
            , "parentheses: 8"
            , "if: 4"
            , "case scrutinee: five"
            , "case alternative: 4"
            , "let body: 7"
            , "lambda body: 6"
            , "lambda case: 6"
            , "where binding without generalisation: 7"
            , "right section of minus: [4,5]"
            , "expression signatures: (True,13)"
            ]
        }

activation :: Program
activation =
    Program
        { programDirectory = "fixtures/switch/activation"
        , programModules = ["Arithmetic.hs", "Main.hs"]
        , programBaseline =
            [ "inlined: 42"
            , "polymorphic at Int: 5"
            , "polymorphic at Double: 1.75"
            , "monomorphic at Double: 3.0"
            , "difference: 6"
            , "two sites: 13"
            ]
        }

rejections :: Program
rejections =
    Program
        { programDirectory = "fixtures/switch/rejections"
        , programModules = ["Main.hs", "OtherFile.hs", "RightSection.hs", "SameFile.hs", "TextMismatch.hs"]
        , programBaseline =
            [ "prefix use: 5"
            , "qualified use: 5"
            , "plain use: 5"
            , "right section: [2,3]"
            , "left section: [11,12]"
            , "before pragma: 8"
            , "after pragma: 9"
            , "before own pragmas: 8"
            , "beyond file: 9"
            , "shifted text: 10"
            , "commented: 4"
            , "aliased: 5"
            , "sliced: [1,2]"
            , "section: 6"
            , "missing: 4"
            ]
        }

notCandidates :: Program
notCandidates =
    Program
        { programDirectory = "fixtures/switch/not-candidates"
        , programModules = ["Main.hs", "Negation.hs", "Outside.hs", "OwnPlus.hs"]
        , programBaseline = ["negated: -7", "incremented: 8", "own sum: 12", "outside sum: 7"]
        }

booleanFixity :: Program
booleanFixity = Program "fixtures/switch/boolean-fixity" ["Main.hs"] ["[False,False,True]", "False", "True", "False", "False", "[False,True]", "False"]

enumerations :: Program
enumerations =
    Program
        "fixtures/switch/enumerations"
        ["Backwards.hs", "Main.hs"]
        ["[5,6]", "[3,5]", "[3,4,5]", "[7,5,3]", "Backwards [4,3]", "(North,South)", "(Tagged,(Named,(:!)))"]

enumerationSites :: [Site]
enumerationSites =
    [ term "starts" PlusToMinus 6 15 0 "[3,4]"
    , term "stepped" MinusToPlus 7 16 1 "[5,5]"
    , term "stepped" PlusToMinus 7 23 1 "[3,3]"
    , term "bounded" MinusToPlus 8 16 2 "[5]"
    , term "bounded" PlusToMinus 8 25 2 "[3]"
    , term "descending" PlusToMinus 9 19 3 "[1]"
    , term "descending" PlusToMinus 9 26 3 "[7,3]"
    , term "descending" MinusToPlus 9 35 3 "[7]"
    , term "choices" (Swap "enumeration-constructor" "swap" "North" "South") 28 12 5 "(South,South)"
    , term "choices" (Swap "enumeration-constructor" "swap" "Main.South" "Main.North") 28 19 5 "(North,North)"
    , Site "the start of an overloaded list" MinusToPlus (operatorAt "Backwards.hs" MinusToPlus 16 18) ("backwards" :| []) [(4, "Backwards []")]
    ]
  where
    term name variant line column index changed = Site (Text.unpack name) variant (operatorAt "Main.hs" variant line column) (name :| []) [(index, changed)]

andToOr, orToAnd :: Variant
andToOr = Swap "boolean-connective" "and-to-or" "&&" "||"
orToAnd = Swap "boolean-connective" "or-to-and" "||" "&&"

lessToGreaterEqual, greaterEqualToLess, greaterToLessEqual, lessEqualToGreater, equalToNotEqual, notEqualToEqual :: Variant
lessToGreaterEqual = Swap "comparison-negation" "less-to-greater-equal" "<" ">="
greaterEqualToLess = Swap "comparison-negation" "greater-equal-to-less" ">=" "<"
greaterToLessEqual = Swap "comparison-negation" "greater-to-less-equal" ">" "<="
lessEqualToGreater = Swap "comparison-negation" "less-equal-to-greater" "<=" ">"
equalToNotEqual = Swap "comparison-negation" "equal-to-not-equal" "==" "/="
notEqualToEqual = Swap "comparison-negation" "not-equal-to-equal" "/=" "=="

booleanConstants :: Program
booleanConstants = Program "fixtures/switch/boolean-constants" ["Main.hs"] ["\"tf\""]

booleanConstantSites :: [Site]
booleanConstantSites =
    [ site "base" 13 29 trueToFalse "\"ff\""
    , site "relaxed" 16 40 (Swap "boolean-constant" "false-to-true" "P.False" "P.True") "\"tt\""
    ]
  where
    site name line column variant changed = Site (Text.unpack name) variant (operatorAt "Main.hs" variant line column) (name :| []) [(0, changed)]

trueToFalse, falseToTrue :: Variant
trueToFalse = Swap "boolean-constant" "true-to-false" "True" "False"
falseToTrue = Swap "boolean-constant" "false-to-true" "False" "True"

booleanSite :: FilePath -> NonEmpty Text -> Int -> Int -> Variant -> [(Int, String)] -> Site
booleanSite file path line column variant = Site ("Boolean at " <> file <> ":" <> show line <> ":" <> show column) variant (operatorAt file variant line column) path

mainBoolean :: Int -> Int -> Variant -> [(Int, String)] -> Site
mainBoolean = booleanSite "Main.hs" ("main" :| [])

booleanPatternCoverage :: Program
booleanPatternCoverage = Program "fixtures/switch/boolean-pattern-coverage" ["Main.hs"] ["\"gcpb\""]

conditionalFlag :: Site
conditionalFlag = mainBoolean 16 47 falseToTrue [(0, "\"gcpa\"")]

patternCoverageRejection :: FilePath -> Int -> Int -> Variant -> IO RejectedCandidate
patternCoverageRejection file line column variant = rejectedCandidate variant (operatorAt file variant line column) (original variant) (Just (replacement variant)) PatternMatchCoverage ""

booleanCoverageRefusals :: [(FilePath, [IO RejectedCandidate])]
booleanCoverageRefusals = [("Main.hs", [guardRefusal "Main.hs" 6 11 "(True :: Bool)", at 6 12 trueToFalse, at 9 23 falseToTrue, at 13 29 trueToFalse])]
  where
    at = patternCoverageRejection "Main.hs"

booleanScope :: Program
booleanScope = Program "fixtures/switch/boolean-constructor-scope" ["Local.hs", "Main.hs"] ["(True,True,False)", "False"]

qualifiedFalse :: Variant
qualifiedFalse = Swap "boolean-constant" "false-to-true" "P.False" "P.True"

booleanScopeSites :: [Site]
booleanScopeSites =
    [ booleanSite "Local.hs" ("swappedName" :| []) 18 11 qualifiedFalse [(0, "(True,True,True)")]
    , mainBoolean 14 12 qualifiedFalse [(1, "True")]
    ]

booleanScopeRefusals :: [(FilePath, [IO RejectedCandidate])]
booleanScopeRefusals =
    [ ("Local.hs", [refusal "Local.hs" 14 13 trueToFalse "Local"])
    , ("Main.hs", [refusal "Main.hs" 9 10 (Swap "boolean-constant" "true-to-false" "One.True" "One.False") ""])
    ]
  where
    refusal file line column variant = rejectedCandidate variant (operatorAt file variant line column) (original variant) (Just (replacement variant)) ReplacementNotInScope

extrema :: Program
extrema =
    Program
        "fixtures/switch/extrema"
        ["Main.hs"]
        ["(2,7)", "(-4,7)", "(-128,127)", "(LT,GT)", "Tie", "exception", "exception", "exception", "(2,2)"]

extremumSites :: [Site]
extremumSites =
    [ site "lower" 14 9 (Swap "extremum" "min-to-max" "min" "max") [(0, "(7,7)"), (4, "exception")]
    , site "higher" 15 16 (Swap "extremum" "max-to-min" "`P.max`" "`P.min`") [(0, "(2,2)"), (5, "Tie")]
    , site "least" 18 9 (Swap "extremum" "minimum-to-maximum" "F.minimum" "F.maximum") [(1, "(7,7)")]
    , site "greatest" 19 12 (Swap "extremum" "maximum-to-minimum" "maximum" "minimum") [(1, "(-4,-4)")]
    , site "bottom" 22 10 (Swap "extremum" "min-bound-to-max-bound" "minBound" "maxBound") [(2, "(127,127)"), (3, "(GT,GT)")]
    , site "top" 23 7 (Swap "extremum" "max-bound-to-min-bound" "P.maxBound" "P.minBound") [(2, "(-128,-128)"), (3, "(LT,LT)")]
    ]
  where
    site binding line column variant = Site (Text.unpack binding) variant (operatorAt "Main.hs" variant line column) (binding :| [])

maximumOfTwo :: FilePath -> NonEmpty Text -> Int -> Int -> [(Int, String)] -> Site
maximumOfTwo file binding line column = Site "the greater of two values" variant (operatorAt file variant line column) binding
  where
    variant = Swap "extremum" "max-to-min" "max" "min"

extremumRefusals :: [(FilePath, [IO RejectedCandidate])]
extremumRefusals =
    [
        ( "Main.hs"
        ,
            [ refusal 26 10 (Swap "extremum" "min-to-max" "Only.min" "Only.max") ReplacementNotInScope
            , refusal 29 25 (Swap "extremum" "min-to-max" "min" "max") ReplacementShadowed
            ]
        )
    ]
  where
    refusal line column variant reason = rejectedCandidate variant (operatorAt "Main.hs" variant line column) (original variant) (Just (replacement variant)) reason ""

predicateSlices :: Program
predicateSlices =
    Program
        "fixtures/switch/predicate-slices"
        ["Main.hs"]
        ["([2,4],[3,6])", "([],[])", "(Nothing,Just 3)", "(Just 2,Just 3)", "([2],[2])"]

predicateSliceSites :: [Site]
predicateSliceSites =
    [ site "prefix" 9 takeWhileToDropWhile [(0, "([3,6],[3,6])"), (2, "(Just 3,Just 3)"), (3, "(Just 3,Just 3)")]
    , site "suffix" 10 (Swap "list-slice" "drop-while-to-take-while" "P.dropWhile" "P.takeWhile") [(0, "([2,4],[2,4])"), (2, "(Nothing,Nothing)"), (3, "(Just 2,Just 2)")]
    ]
  where
    site binding line variant = Site (Text.unpack binding) variant (operatorAt "Main.hs" variant line 10) (binding :| [])

takeWhileToDropWhile :: Variant
takeWhileToDropWhile = Swap "list-slice" "take-while-to-drop-while" "takeWhile" "dropWhile"

predicateSliceRefusals :: [(FilePath, [IO RejectedCandidate])]
predicateSliceRefusals =
    [
        ( "Main.hs"
        ,
            [ refusal 11 10 (Swap "list-slice" "take-while-to-drop-while" "Slice.takeWhile" "Slice.dropWhile") ReplacementNotInScope
            , refusal 14 36 takeWhileToDropWhile ReplacementShadowed
            ]
        )
    ]
  where
    refusal line column variant reason = rejectedCandidate variant (operatorAt "Main.hs" variant line column) (original variant) (Just (replacement variant)) reason ""

recordPuns :: Program
recordPuns = Program "fixtures/switch/record-puns" ["Main.hs"] ["(5,5,5)"]

explicitFieldSum :: Site
explicitFieldSum = Site "the explicit sum in a record update" variant (operatorAt "Main.hs" variant 11 82) ("main" :| []) [(0, "(5,5,6)")]
  where
    variant = Swap "fold-monoid" "sum-to-product" "sum" "product"

recordFields :: Program
recordFields = Program "fixtures/switch/record-fields" ["Main.hs"] ["9", "[(8,10),(6,10)]"]

recordFieldSites :: [Site]
recordFieldSites =
    [ Site "an explicit field beside a record wildcard" PlusToMinus (operatorAt "Main.hs" PlusToMinus 8 37) ("construct" :| []) [(0, "5"), (1, "[(4,10),(6,10)]")]
    , Site "the record being updated" MinusToPlus (operatorAt "Main.hs" MinusToPlus 11 28) ("adjust" :| []) [(1, "[(10,10),(8,10)]")]
    , Site "a field updated on either constructor" PlusToMinus (operatorAt "Main.hs" PlusToMinus 11 47) ("adjust" :| []) [(1, "[(8,4),(6,4)]")]
    ]

comprehensions :: Program
comprehensions = Program "fixtures/switch/list-comprehensions" ["Main.hs"] ["([(1,10)],[(3,30)])", "[6]"]

comprehensionSites :: [Site]
comprehensionSites =
    [ negated "Main.hs" "splitModel" 5 31 "k < n" [(0, "([(2,20),(3,30)],[(3,30)])")]
    , negated "Main.hs" "splitModel" 6 31 "k > n" [(0, "([(1,10)],[(1,10),(2,20)])")]
    , negated "Main.hs" "gather" 10 64 "y > n" [(1, "[5]")]
    , site "lower pivot" (Swap "comparison-boundary" "less-to-less-equal" "<" "<=") 5 33 ("splitModel" :| []) 0 "([(1,10),(2,20)],[(3,30)])"
    , site "upper pivot" greater 6 33 ("splitModel" :| []) 0 "([(1,10)],[(2,20),(3,30)])"
    , site "result" PlusToMinus 10 15 ("gather" :| []) 1 "[4]"
    , site "nested generator" MinusToPlus 10 29 ("gather" :| []) 1 "[7,8]"
    , site "local binding" PlusToMinus 10 59 ("gather" :| ["y"]) 1 "[]"
    , site "filter" greater 10 66 ("gather" :| []) 1 "[5,6]"
    , site "lower pivot" lessToGreaterEqual 5 33 ("splitModel" :| []) 0 "([(2,20),(3,30)],[(3,30)])"
    , site "upper pivot" greaterToLessEqual 6 33 ("splitModel" :| []) 0 "([(1,10)],[(1,10),(2,20)])"
    , site "filter" greaterToLessEqual 10 66 ("gather" :| []) 1 "[5]"
    ]
  where
    greater = Swap "comparison-boundary" "greater-to-greater-equal" ">" ">="
    site name variant line column path index changed = Site name variant (operatorAt "Main.hs" variant line column) path [(index, changed)]

extendedComprehensions :: Program
extendedComprehensions =
    Program
        "fixtures/switch/list-comprehensions/extended"
        ["Main.hs", "Monadic.hs", "Parallel.hs", "Transformed.hs"]
        ["[Nothing,Nothing,Just 7,Nothing]", "[(2,4)]", "[Nothing,Just (1,2)]", "[[3],[1,2]]", "[1,2]", "[True]"]

extendedComprehensionSites :: [Site]
extendedComprehensionSites =
    [ negated "Parallel.hs" "pairs" 6 38 "x < n" [(1, "[(3,4)]")]
    , negated "Transformed.hs" "groups" 8 29 "x > 0" [(3, "[[0]]")]
    , negated "Monadic.hs" "rows" 15 48 "n < limit" [(5, "[]")]
    , site "Monadic.hs" "select" PlusToMinus 9 22 0 "[Nothing,Nothing,Just (-1),Nothing]"
    , site "Monadic.hs" "select" less 9 48 0 "[Nothing,Nothing,Just 7,Just 8]"
    , site "Parallel.hs" "pairs" MinusToPlus 6 29 1 "[]"
    , site "Parallel.hs" "pairs" less 6 40 1 "[(2,4),(3,3)]"
    , site "Parallel.hs" "pairs" PlusToMinus 6 54 1 "[(2,2)]"
    , site "Monadic.hs" "paired" MinusToPlus 12 54 2 "[Nothing,Just (1,4)]"
    , site "Transformed.hs" "groups" GreaterToGreaterEqual 8 31 3 "[[3],[0,1,2]]"
    , site "Transformed.hs" "groups" less 8 52 3 "[[1,2,3]]"
    , site "Transformed.hs" "prefix" (Swap "list-slice" "take-to-drop" "take" "drop") 11 34 4 "[3,4]"
    , site "Transformed.hs" "prefix" MinusToPlus 11 42 4 "[1,2,3,4]"
    , site "Monadic.hs" "rows" less 15 50 5 "[]"
    , site "Monadic.hs" "select" lessToGreaterEqual 9 48 0 "[Nothing,Nothing,Nothing,Just 8]"
    , site "Monadic.hs" "rows" lessToGreaterEqual 15 50 5 "[]"
    , mainBoolean 14 27 trueToFalse [(5, "[False]")]
    , site "Parallel.hs" "pairs" lessToGreaterEqual 6 40 1 "[(3,4)]"
    , site "Transformed.hs" "groups" greaterToLessEqual 8 31 3 "[[0]]"
    , site "Transformed.hs" "groups" lessToGreaterEqual 8 52 3 "[[1,2],[3]]"
    ]
  where
    less = Swap "comparison-boundary" "less-to-less-equal" "<" "<="
    site file name variant line column index changed = Site (Text.unpack name) variant (operatorAt file variant line column) (name :| []) [(index, changed)]

fixitySites :: [Site]
fixitySites =
    [ negated "Main.hs" "between" 11 17 "a < b" [(0, "[False,True,False]")]
    , negated "Main.hs" "between" 11 26 "b <= c" [(0, "[True,False,False]")]
    , negated "Main.hs" "ands" 12 14 "a" [(1, "True")]
    , negated "Main.hs" "ands" 12 19 "b" []
    , negated "Main.hs" "ands" 12 19 "b && c" []
    , negated "Main.hs" "ands" 12 24 "c" []
    , negated "Main.hs" "ors" 13 13 "a" []
    , negated "Main.hs" "ors" 13 18 "b" [(2, "False")]
    , negated "Main.hs" "ors" 13 18 "b || c" [(2, "False")]
    , negated "Main.hs" "ors" 13 23 "c" []
    , negated "Main.hs" "conflict" 14 18 "a" [(3, "True")]
    , negated "Main.hs" "conflict" 14 23 "b" []
    , negated "Main.hs" "loose" 15 21 "b" [(4, "True")]
    , negated "Main.hs" "loose" 15 26 "c" []
    , negated "Main.hs" "parenthesized" 16 23 "(a && b)" [(5, "[True,True]")]
    , negated "Main.hs" "parenthesized" 16 24 "a" [(5, "[True,True]")]
    , negated "Main.hs" "parenthesized" 16 29 "b" []
    , negated "Main.hs" "parenthesized" 16 35 "c" [(5, "[True,False]")]
    , negated "Main.hs" "section" 17 16 "a" [(6, "True")]
    , negated "Main.hs" "section" 17 16 "a && b" [(6, "True")]
    , negated "Main.hs" "section" 17 21 "b" []
    , site "between" (Swap "comparison-boundary" "less-to-less-equal" "<" "<=") 11 19 0 "[False,True,True]"
    , site "between" andToOr 11 23 0 "[True,True,True]"
    , site "between" (Swap "comparison-boundary" "less-equal-to-less" "<=" "<") 11 28 0 "[False,False,False]"
    , site "ands" andToOr 12 16 1 "True"
    , site "ors" orToAnd 13 20 2 "False"
    , site "loose" andToOr 15 23 4 "True"
    , site "parenthesized" andToOr 16 26 5 "[True,True]"
    , site "parenthesized" orToAnd 16 32 5 "[False,False]"
    , site "<+>" (Swap "comparison-negation" "not-equal-to-equal" "(/=)" "(==)") 5 9 3 "True"
    , site "<.>" (Swap "comparison-negation" "equal-to-not-equal" "(==)" "(/=)") 9 9 4 "True"
    , site "between" lessToGreaterEqual 11 19 0 "[False,True,False]"
    , site "between" lessEqualToGreater 11 28 0 "[True,False,False]"
    , mainBoolean 22 17 falseToTrue [(1, "True")]
    , mainBoolean 22 23 trueToFalse []
    , mainBoolean 22 28 trueToFalse []
    , mainBoolean 23 16 falseToTrue []
    , mainBoolean 23 22 trueToFalse [(2, "False")]
    , mainBoolean 23 27 falseToTrue []
    , mainBoolean 24 21 falseToTrue [(3, "True")]
    , mainBoolean 24 27 trueToFalse []
    , mainBoolean 24 32 falseToTrue [(3, "True")]
    , mainBoolean 25 18 trueToFalse [(4, "True")]
    , mainBoolean 25 23 falseToTrue [(4, "True")]
    , mainBoolean 25 29 trueToFalse []
    , mainBoolean 26 26 falseToTrue [(5, "[True,True]")]
    , mainBoolean 26 32 trueToFalse []
    , mainBoolean 26 37 falseToTrue [(5, "[True,True]")]
    , mainBoolean 26 58 falseToTrue []
    , mainBoolean 26 64 falseToTrue []
    , mainBoolean 26 70 trueToFalse [(5, "[False,False]")]
    , mainBoolean 27 20 falseToTrue [(6, "True")]
    , mainBoolean 27 26 trueToFalse []
    , mainBoolean 27 31 falseToTrue [(6, "True")]
    ]
  where
    site name variant line column index changed = Site (Text.unpack name) variant (operatorAt "Main.hs" variant line column) (name :| []) [(index, changed)]

fixityRefusals :: [(FilePath, [IO RejectedCandidate])]
fixityRefusals =
    [("Main.hs", [refused andToOr 12 21, refused orToAnd 13 15, refused andToOr 14 20, refused andToOr 17 18, refused orToAnd 17 23])]
  where
    refused variant line column = rejectedCandidate variant (operatorAt "Main.hs" variant line column) (original variant) (Just (replacement variant)) ReplacementReadsDifferently "fixity"

multiWayIf :: Program
multiWayIf = Program "fixtures/switch/multi-way-if" ["Main.hs"] ["[3,-3]"]

multiWaySites :: [Site]
multiWaySites =
    [ negated "Main.hs" "score" 10 11 "value < threshold" [(0, "[3,9]")]
    , site "the pattern guard" (Swap "comparison-boundary" "greater-equal-to-greater" ">=" ">") 8 36 [] [(0, "[10,-3]")]
    , site "the local guard binding" PlusToMinus 9 30 ["points"] [(0, "[-3,-3]")]
    , site "the second condition" (Swap "comparison-boundary" "less-to-less-equal" "<" "<=") 10 17 [] []
    , site "the second result" MinusToPlus 10 38 [] [(0, "[3,1]")]
    , site "the unused result" PlusToMinus 11 30 [] []
    , site "the pattern guard" greaterEqualToLess 8 36 [] [(0, "[10,2]")]
    , site "the second condition" lessToGreaterEqual 10 17 [] [(0, "[3,9]")]
    ]
  where
    site name variant line column path = Site name variant (operatorAt "Main.hs" variant line column) ("score" :| path)

uncovered :: Program
uncovered =
    Program
        { programDirectory = "fixtures/switch/uncovered"
        , programModules = ["Main.hs", "MethodDispatch.hs", "ReversedList.hs", "Synonym.hs", "Uncovered.hs"]
        , programBaseline =
            [ "accepted: 42"
            , "instance method: 42"
            , "pattern binding: (42,3)"
            , "list element: [1,42]"
            , "do statement: Just 42"
            , "pattern guard: 42"
            , "let guard: 42"
            , "pattern synonym builder: 42"
            , "pair: (12,7)"
            , "section: (True,14,'x')"
            , "unboxed: 15"
            , "reversed: [7,12]"
            , "method dispatch: (5,7,0)"
            ]
        }

{- | A program whose module holds a plus sign at line 0 between two plus signs that the plugin would accept.
A line pragma puts the middle one at line 0, and a second one restores the physical line numbers.
-}
unrepresentable :: Program
unrepresentable =
    Program
        { programDirectory = "fixtures/switch/unrepresentable"
        , programModules = ["Main.hs", "ZeroLine.hs"]
        , programBaseline = ["before: 8", "at zero: 9", "after: 10"]
        }

{- | A program whose runs leave trace files.
It calls one function, takes one of two branches of another, never calls a third, and calls a fourth a thousand and one times.
Between the first call of the fourth function and the others, it removes the file that @FIXTURE_REMOVE@ names, when that variable holds a path.
-}
traced :: Program
traced =
    Program
        { programDirectory = "fixtures/switch/trace"
        , programModules = ["Main.hs", "Traced.hs"]
        , programBaseline = ["taken: 42", "branched: 4", "repeated once: 3", "repeated many: 503500"]
        }

{- | A program whose plus sign ignores its operand @undefined@, while its mutant forces that operand.
Its minus sign divides by zero, while its mutant doesn't.
It reports both values through its copy of @Report.hs@, so an exception on either side of a switch gives a line of its own.
With @FIXTURE_UNCAUGHT@ set, it prints the first value alone without the report, so the plus sign's mutant ends the run with its exception.
-}
laziness :: Program
laziness =
    Program
        { programDirectory = "fixtures/switch/laziness"
        , programModules = ["Lazy.hs", "Main.hs", "Report.hs"]
        , programBaseline = ["ignoring: Lazy 7", "divided: threw ArithException"]
        }

literate :: Program
literate =
    Program
        { programDirectory = "fixtures/switch/literate"
        , programModules = ["Bird.lhs", "Latex.lhs", "LiterateCpp.lhs", "Main.hs"]
        , programBaseline = ["4", "[False,True]", "(8,5)", "7"]
        }

literateSites :: [Site]
literateSites =
    [ Site "addition in a bird track" PlusToMinus (operatorAt "Bird.lhs" PlusToMinus 6 14) ("step" :| []) [(0, "2")]
    , Site "an operator immediately after the bird track" PlusToMinus (operatorAt "Bird.lhs" PlusToMinus 10 2) ("adjacent" :| []) [(3, "5")]
    , Site "the comparison boundary in a code block" GreaterToGreaterEqual (operatorAt "Latex.lhs" GreaterToGreaterEqual 7 22) ("over" :| []) [(1, "[True,True]")]
    , Site "the opposite comparison in a code block" greaterToLessEqual (operatorAt "Latex.lhs" greaterToLessEqual 7 22) ("over" :| []) [(1, "[True,False]")]
    , Site "addition beside a macro in a code block" PlusToMinus (operatorAt "LiterateCpp.lhs" PlusToMinus 11 13) ("shift" :| []) [(2, "(2,5)")]
    ]

literateFold :: Occurrence
literateFold = operatorAt "LiterateCpp.lhs" foldVariant 14 16

absorbed :: Program
absorbed =
    Program
        { programDirectory = "fixtures/switch/absorbed"
        , programModules = ["Absorbed.hs", "Main.hs"]
        , programBaseline = ["absorbed sum: 5"]
        }

{- | A program whose line pragmas name the module's own file and put one plus sign on the reported position of another, twice.
The pragma of the first pair moves the later sign onto the earlier one's place.
The pragma of the second pair moves the earlier sign onto the later one's place.
In each pair, the sign in its place is the mutant, and the moved sign is a rejected candidate with the same span.
Another module's pragma moves a sign onto a plus sign inside a string, so that moved sign is a rejected candidate beside no mutant.
-}
collision :: Program
collision =
    Program
        { programDirectory = "fixtures/switch/collision"
        , programModules = ["Collision.hs", "Displaced.hs", "Main.hs"]
        , programBaseline = ["early: 3", "later: 7", "front: 11", "after: 15", "shifted: 7"]
        }

{- | A program with unchanged source lines, a macro expansion, and a macro named like a replacement.
The expanded line keeps the original plus sign's column.
-}
preprocessed :: Program
preprocessed =
    Program
        { programDirectory = "fixtures/switch/preprocessed"
        , programModules = ["Kept.hs", "Macro.hs", "Main.hs", "NoMacro.hs"]
        , programBaseline = ["sum: 3", "plus one: 5", "shifted: 5", "kept: 7", "offset: 5", "tight: 5"]
        }

{- | A program whose plus signs stand after a tab, in a file with a byte order mark, and after characters beyond ASCII.
Those characters stand before the sign on its own line and on an earlier line, and the lines repeat the files of the first experiment of this unit.
Every sign stays in its place, since GHC's span in the buffer that it lexed counts each code point as one, a tab included.
-}
positions :: Program
positions =
    Program
        { programDirectory = "fixtures/switch/positions"
        , programModules = ["Bom.hs", "Main.hs", "NonAscii.hs", "Tabs.hs"]
        , programBaseline = ["t1: 3", "t3: 7", "t5: 11", "t6: 22", "marked: 2", "m1: 2", "m3: 3", "m4: 5", "m5: 8"]
        }

{- | A program whose modules give the spelling @-@ of the plus sign's replacement other meanings in their top-level scope.
One module hides it, one hides it and defines its own, and one imports another module's in place of the Prelude's.
One holds both at once, and one imports @+@ alone without the implicit Prelude.
Three modules keep the method of @Num@ as the one meaning of the unqualified spelling.
They do so through an explicit import list, through a re-export of another module, and beside another module's minus sign imported qualified.
Two more modules hide the replacement, one in a right section and one beside an argument that binds it, so each of their signs fails two checks.
A last module hides the plus sign, the replacement of its minus sign.
Four modules hold record fields: a field @-@ declared with its selector, the same field imported, a field @-.@, and a field @-@ without a selector function.
-}
scope :: Program
scope =
    Program
        { programDirectory = "fixtures/switch/scope"
        , programModules = ["Both.hs", "DashField.hs", "Hidden.hs", "HiddenPlus.hs", "Imported.hs", "Listed.hs", "Main.hs", "NoPrelude.hs", "NoSelector.hs", "Ops.hs", "Own.hs", "Qualified.hs", "Reexport.hs", "Reexported.hs", "RightHidden.hs", "Selector.hs", "SelectorUser.hs", "ShadowedHidden.hs"]
        , programBaseline = ["listed: 7", "reexported: 7", "hidden: 7", "own: 7", "imported: 7", "both: 7", "no prelude: 7", "qualified: 7", "hidden section: [2,3]", "shadowed hidden: 7", "hidden plus: -1", "selector: 7", "selector user: 7", "dash field: 7", "no selector: 7"]
        }

{- | A program whose declarations each bind the spelling @-@ of the plus sign's replacement, beside two declarations that keep their mutants.
The bindings stand in an argument pattern, a lambda's pattern, a @case@ alternative, and @let@ and @where@ bindings of a function and of a pattern.
Others stand in a pattern guard, a @let@ guard, a statement of a @do@ block, and a generator of a list comprehension.
The last two stand in record patterns with a wildcard and with a pun.
A module that the declarations import qualified names the record's field @-@, so the wildcard binds it without the spelling in the declaration's text.
One declaration binds the spelling in a branch that doesn't cover its plus sign, and the two kept declarations bind another operator or nothing.
A further module holds a plus sign in a @where@ binding whose top-level declaration binds the minus sign, and a minus sign whose declaration binds the plus sign.
-}
shadowing :: Program
shadowing =
    Program
        { programDirectory = "fixtures/switch/shadowing"
        , programModules = ["Fields.hs", "Main.hs", "Mutual.hs", "Nested.hs", "OwnField.hs", "Shadowing.hs"]
        , programBaseline =
            [ "untouched: 7"
            , "other operator: 7"
            , "argument: 7"
            , "lambda: 7"
            , "alternative: 7"
            , "let function: 7"
            , "let pattern: 7"
            , "where function: 7"
            , "where pattern: 7"
            , "pattern guard: 7"
            , "let guard: 7"
            , "statement: 7"
            , "generator: 7"
            , "wildcard: 7"
            , "pun: 7"
            , "branch: 7"
            , "nested: 7"
            , "plus argument: -1"
            , "own field: 7"
            , "mutual: 4"
            ]
        }

-- | The two variants of the operator @arithmetic-operator@.
type Variant :: Type
data Variant
    = PlusToMinus
    | MinusToPlus
    | GreaterToGreaterEqual
    | Swap Text Text Text Text
    | -- | A test variant that puts @negate@ of @Num@ in place of @+@, so the two Core types differ.
      PlusToNegate
    | -- | A test variant that puts @/@ of @Fractional@ in place of @+@, so Core Lint rejects the dictionary.
      PlusToDivide
    | -- | The variant of 'timesCatalog' that puts @*@ of @Num@ in place of @+@.
      PlusToTimes
    | -- | The product's @minus-to-plus@ as 'timesCatalog' holds it, under that catalog's operator.
      RenamedMinusToPlus
    deriving stock (Eq, Show)

{- | A span of source text on one line of a file of a program, and the text that it covers.
The file is relative to the program's directory, so it's also the source path that a manifest gives the file.
-}
type Occurrence :: Type
data Occurrence = Occurrence
    { occurrenceFile :: FilePath
    , occurrenceLine :: Int
    , occurrenceStartColumn :: Int
    , occurrenceEndColumn :: Int
    -- ^ One past the last character.
    , occurrenceText :: Text
    }
    deriving stock (Eq, Show)

-- | The one-character operator of the variant at this line and column.
operatorAt :: FilePath -> Variant -> Int -> Int -> Occurrence
operatorAt file variant line column = Occurrence file line column (column + Text.length (original variant)) (original variant)

{- | An occurrence that the plugin is to switch, as the manifest lists it, and the lines that its activation changes.
Each change gives the zero-based index of a printed line and the line printed in its place.
-}
type Site :: Type
data Site = Site
    { siteDescription :: String
    , siteVariant :: Variant
    , siteOccurrence :: Occurrence
    , siteDeclarationPath :: NonEmpty Text
    , siteChanges :: [(Int, String)]
    }

{- | One site per form that the traversal covers in this cycle.
The sites follow the order of the lines that 'forms' prints, and each changes the line at its own index.
-}
formBoundaries :: [Site]
formBoundaries =
    [ negated "Forms.hs" "guardSize" 29 7 "n + 1 > 10" [(2, "guard: small")]
    , negated "Forms.hs" "conditional" 55 20 "a > 0" [(9, "if: 0")]
    , boundarySite "Forms.hs" 29 13 "guardSize"
    , boundarySite "Forms.hs" 55 22 "conditional"
    , Site "the size guard" greaterToLessEqual (operatorAt "Forms.hs" greaterToLessEqual 29 13) ("guardSize" :| []) [(2, "guard: small")]
    , Site "the conditional" greaterToLessEqual (operatorAt "Forms.hs" greaterToLessEqual 55 22) ("conditional" :| []) [(9, "if: 0")]
    , Site "the equality around an infix operand" equalToNotEqual (operatorAt "Forms.hs" equalToNotEqual 49 24) ("infixOperand" :| []) [(7, "infix operand: False")]
    ]

tracedCondition :: Site
tracedCondition = negated "Traced.hs" "branched" 7 17 "a > 0" [(1, "branched: 105")]

tracedBoundary, tracedOpposite, uncoveredBoundary :: Site
tracedBoundary = boundarySite "Traced.hs" 7 19 "branched"
tracedOpposite = Site "the opposite branch" greaterToLessEqual (operatorAt "Traced.hs" greaterToLessEqual 7 19) ("branched" :| []) [(1, "branched: 105")]
uncoveredBoundary = boundarySite "Uncovered.hs" 29 24 "letGuarded"

boundarySite :: FilePath -> Int -> Int -> Text -> Site
boundarySite file line column binding = Site "comparison at a strict boundary" GreaterToGreaterEqual (operatorAt file GreaterToGreaterEqual line column) (binding :| []) []

formSites :: [Site]
formSites =
    zipWith
        (\index site -> site index)
        [0 ..]
        [ formSite "the right-hand side of a top-level function" PlusToMinus 22 21 ("functionSum" :| []) "top-level function: 1"
        , formSite "the right-hand side of a top-level variable" PlusToMinus 25 18 ("variableSum" :| []) "top-level variable: 38"
        , formSite "a guard" PlusToMinus 29 9 ("guardSize" :| []) "guard: small"
        , formSite "a function bound in where" PlusToMinus 35 16 ("whereStep" :| ["step"]) "where binding: 6"
        , formSite "a function bound in let" MinusToPlus 38 33 ("letStep" :| ["decrement"]) "let binding: 8"
        , formSite "a function bound in let inside a function bound in where" PlusToMinus 43 31 ("nestedStep" :| ["outer", "inner"]) "nested bindings: 6"
        , formSite "an argument of a function application" MinusToPlus 46 20 ("applied" :| []) "function application: 13"
        , formSite "an operand of an infix application" PlusToMinus 49 20 ("infixOperand" :| []) "infix operand: False"
        , formSite "parentheses" PlusToMinus 52 22 ("parenthesised" :| []) "parentheses: 6"
        , formSite "a branch of an if expression" MinusToPlus 55 33 ("conditional" :| []) "if: 6"
        , formSite "a case scrutinee" PlusToMinus 58 24 ("scrutinised" :| []) "case scrutinee: other"
        , formSite "a case alternative" MinusToPlus 65 12 ("alternative" :| []) "case alternative: 6"
        , formSite "a let body" PlusToMinus 68 42 ("letBody" :| []) "let body: 5"
        , formSite "a lambda body" MinusToPlus 71 22 ("lambdaBody" :| []) "lambda body: 8"
        , formSite "an alternative of a lambda with case" PlusToMinus 76 12 ("lambdaCase" :| []) "lambda case: 4"
        ]
  where
    formSite :: String -> Variant -> Int -> Int -> NonEmpty Text -> String -> Int -> Site
    formSite description variant line column path changed index =
        Site description variant (operatorAt "Forms.hs" variant line column) path [(index, changed)]

{- | The site of 'forms' in a function bound in @where@ that GHC doesn't generalise, because @MonoLocalBinds@ is on and the function uses a variable of its enclosing function.
The binding arrives as a bare function binding instead of one inside an abstraction.
-}
monomorphicSite :: Site
monomorphicSite =
    Site
        "a function bound in where without generalisation"
        PlusToMinus
        (operatorAt "Monomorphic.hs" PlusToMinus 8 17)
        ("offsetStep" :| ["shift"])
        [(15, "where binding without generalisation: 3")]

-- | The site of 'forms' that's the operator of a right section of the minus sign, which @LexicalNegation@ makes of a minus sign before a space and a literal.
lexicalSectionSite :: Site
lexicalSectionSite =
    Site
        "the minus sign of a right section under LexicalNegation"
        MinusToPlus
        (operatorAt "LexicalSection.hs" MinusToPlus 6 20)
        ("decremented" :| [])
        [(16, "right section of minus: [6,7]")]

signatureSites :: [Site]
signatureSites =
    [ Site "the subtraction at Word" MinusToPlus (operatorAt "Main.hs" MinusToPlus 49 23) ("annotated" :| []) [(17, "expression signatures: (False,13)")]
    , Site "the addition at an explicit function type" prefix (operatorAt "Main.hs" prefix 50 8) ("annotated" :| []) [(17, "expression signatures: (True,7)")]
    , Site "equality after an explicit conversion" equalToNotEqual (operatorAt "Main.hs" equalToNotEqual 49 36) ("annotated" :| []) [(17, "expression signatures: (False,13)")]
    , Site "the upper bound of Word" bound (operatorAt "Main.hs" bound 49 39) ("annotated" :| []) [(17, "expression signatures: (False,13)")]
    ]
  where
    prefix = Swap "arithmetic-operator" "plus-to-minus" "(+)" "(-)"
    bound = Swap "extremum" "max-bound-to-min-bound" "maxBound" "minBound"

-- | The site of 'activation' in the @INLINE@ function, which the other module inlines at @-O1@.
inlinedSite :: Site
inlinedSite =
    Site
        "the plus sign of the INLINE function, which the other module inlines at O1,"
        PlusToMinus
        (operatorAt "Arithmetic.hs" PlusToMinus 4 15)
        ("inlined" :| [])
        [(0, "inlined: 40")]

-- | The sites of 'activation'.
activationSites :: [Site]
activationSites =
    [ inlinedSite
    , Site
        "the plus sign under a Num constraint, used at Int and at Double,"
        PlusToMinus
        (arithmetic PlusToMinus 8 24)
        ("polymorphicSum" :| [])
        [(1, "polymorphic at Int: 1"), (2, "polymorphic at Double: 1.25")]
    , Site "the plus sign at Double" PlusToMinus (arithmetic PlusToMinus 11 19) ("doubleSum" :| []) [(3, "monomorphic at Double: 2.0")]
    , Site "the minus sign" MinusToPlus (arithmetic MinusToPlus 14 20) ("difference" :| []) [(4, "difference: 14")]
    , Site "the plus sign of two sites in one function" PlusToMinus (arithmetic PlusToMinus 17 20) ("twoSites" :| []) [(5, "two sites: 5")]
    , Site "the minus sign of two sites in one function" MinusToPlus (arithmetic MinusToPlus 17 24) ("twoSites" :| []) [(5, "two sites: 15")]
    ]
  where
    arithmetic :: Variant -> Int -> Int -> Occurrence
    arithmetic = operatorAt "Arithmetic.hs"

-- | The source patches and observable changes of the accepted sites in 'rejections'.
rejectionSites :: [Site]
rejectionSites =
    [ written "prefixUse" 7 17 (plus "(+)" "(-)") 0 "prefix use: 1"
    , written "qualifiedUse" 10 22 (plus "P.+" "P.-") 1 "qualified use: 1"
    , written "commented" 16 15 (plus "( {- keep + 雪 -} + {- + -} )" "( {- keep + 雪 -} - {- + -} )") 10 "commented: 2"
    , written "aliased" 19 32 (plus "(P.+)" "(P.-)") 11 "aliased: 1"
    , written "sliced" 22 14 (Swap "list-slice" "take-to-drop" "`P.take`" "`P.drop`") 12 "sliced: [3,4]"
    , written "section" 25 14 (plus "P.+" "P.-") 13 "section: 0"
    , Site "the plain plus sign" PlusToMinus (operatorAt "TextMismatch.hs" PlusToMinus 13 18) ("plainUse" :| []) [(2, "plain use: 1")]
    , Site "the plus sign of the left section" PlusToMinus (operatorAt "RightSection.hs" PlusToMinus 7 23) ("leftSection" :| []) [(4, "left section: [9,8]")]
    , Site "the plus sign before the LINE pragma" PlusToMinus (operatorAt "OtherFile.hs" PlusToMinus 4 20) ("beforePragma" :| []) [(5, "before pragma: 6")]
    , Site
        "the plus sign before the LINE pragmas that name the module's own file"
        PlusToMinus
        (operatorAt "SameFile.hs" PlusToMinus 4 24)
        ("beforeOwnPragmas" :| [])
        [(7, "before own pragmas: 6")]
    ]
  where
    plus :: Text -> Text -> Variant
    plus = Swap "arithmetic-operator" "plus-to-minus"
    written :: Text -> Int -> Int -> Variant -> Int -> String -> Site
    written binding line column variant index output = Site (Text.unpack binding) variant (operatorAt "TextMismatch.hs" variant line column) (binding :| []) [(index, output)]

{- | The accepted site of 'notCandidates', the plus sign beside the negation.
The module with its own plus sign holds no Prelude operator, because its scope would resolve the patched spelling of one to its own operator.
-}
nonCandidateSites :: [Site]
nonCandidateSites =
    [Site "the plus sign beside the negation" PlusToMinus (operatorAt "Negation.hs" PlusToMinus 7 19) ("incremented" :| []) [(1, "incremented: 6")]]

-- | The accepted site of 'uncovered', in a top-level function.
uncoveredSite :: Site
uncoveredSite = Site "the plus sign of the top-level function" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 9 16) ("accepted" :| []) [(0, "accepted: 40")]

listElementSite :: Site
listElementSite = Site "the addition in a list literal" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 15 17) ("listed" :| []) [(3, "list element: [1,38]")]

uncoveredModuleSites :: [Site]
uncoveredModuleSites =
    [ negated "Uncovered.hs" "letGuarded" 29 22 "y > 0" [(6, "let guard: 0")]
    , (negated "Uncovered.hs" "grouped" 36 11 "x + 1 == 6" [(2, "pattern binding: (42,0)")]){siteDeclarationPath = "grouped" :| ["result, _spare"]}
    , uncoveredSite
    , Site "the written Show method" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 6 31) ("instance Show Meters" :| ["show"]) [(1, "instance method: 40")]
    , uncoveredBoundary
    , Site "the let guard comparison" greaterToLessEqual (operatorAt "Uncovered.hs" greaterToLessEqual 29 24) ("letGuarded" :| []) [(6, "let guard: 0")]
    , Site "the tuple guard equality" equalToNotEqual (operatorAt "Uncovered.hs" equalToNotEqual 36 17) ("grouped" :| ["result, _spare"]) [(2, "pattern binding: (42,0)")]
    , doSite
    , listElementSite
    , Site "the constructor pattern binding" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 12 30) ("patternBound" :| []) [(2, "pattern binding: (38,3)")]
    , Site "the guard of a tuple binding" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 36 13) ("grouped" :| ["result, _spare"]) [(2, "pattern binding: (42,0)")]
    , Site "the unused tuple field" MinusToPlus (operatorAt "Uncovered.hs" MinusToPlus 36 35) ("grouped" :| ["result, _spare"]) []
    , Site "the local function of a tuple binding" MinusToPlus (operatorAt "Uncovered.hs" MinusToPlus 39 20) ("grouped" :| ["result, _spare", "step"]) [(2, "pattern binding: (42,7)")]
    , Site "the expression matched by a pattern guard" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 24 25) ("patternGuarded" :| []) [(5, "pattern guard: 40")]
    , Site "the local binding of a let guard" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 29 17) ("letGuarded" :| ["y"]) [(6, "let guard: 40")]
    ]

methodSites :: [Site]
methodSites =
    [ site "the overriding method condition" (Swap "condition-negation" "" "raw >= boundary" "not (raw >= boundary)") 23 11 ("instance Weight Disk" :| ["adjust"]) "(5,0,5)"
    , site "the class default" PlusToMinus 10 25 ("class Weight" :| ["adjust"]) "(-1,7,0)"
    , site "the instance method used by the default" MinusToPlus 15 24 ("instance Weight Rod" :| ["factor"]) "(7,7,0)"
    , site "the overriding method guard" (Swap "comparison-boundary" "greater-equal-to-greater" ">=" ">") 23 15 ("instance Weight Disk" :| ["adjust"]) "(5,0,0)"
    , site "the overriding method guard" greaterEqualToLess 23 15 ("instance Weight Disk" :| ["adjust"]) "(5,0,5)"
    , site "the local function of an overriding method" PlusToMinus 26 21 ("instance Weight Disk" :| ["adjust", "local"]) "(5,-1,0)"
    ]
  where
    site :: String -> Variant -> Int -> Int -> NonEmpty Text -> String -> Site
    site name variant line column path result = Site name variant (operatorAt "MethodDispatch.hs" variant line column) path [(12, "method dispatch: " <> result)]

tupleSites :: [Site]
tupleSites =
    [ Site "the first tuple element" PlusToMinus (operatorAt "Main.hs" PlusToMinus 32 15) ("paired" :| []) [(8, "pair: (8,7)")]
    , Site "the second tuple element" MinusToPlus (operatorAt "Main.hs" MinusToPlus 32 22) ("paired" :| []) [(8, "pair: (12,13)")]
    , Site "the present tuple section argument" PlusToMinus (operatorAt "Main.hs" PlusToMinus 35 20) ("withMiddle" :| []) [(9, "section: (True,6,'x')")]
    , mainBoolean 25 46 trueToFalse [(9, "section: (False,14,'x')")]
    , Site "the demanded unboxed tuple element" PlusToMinus (operatorAt "Main.hs" PlusToMinus 38 23) ("unboxed" :| []) [(10, "unboxed: 5")]
    , Site "the unused unboxed tuple element" MinusToPlus (operatorAt "Main.hs" MinusToPlus 38 30) ("unboxed" :| []) []
    ]

reversedListSites :: [Site]
reversedListSites =
    [ Site "the first overloaded list element" PlusToMinus (operatorAt "ReversedList.hs" PlusToMinus 16 17) ("elements" :| []) [(11, "reversed: [7,8]")]
    , Site "the second overloaded list element" MinusToPlus (operatorAt "ReversedList.hs" MinusToPlus 16 24) ("elements" :| []) [(11, "reversed: [13,12]")]
    ]

doSite :: Site
doSite = Site "the written operator in a do statement" PlusToMinus (operatorAt "Uncovered.hs" PlusToMinus 20 17) ("stepped" :| []) [(4, "do statement: Just 38")]

-- | The plus signs of 'uncovered' in forms that the traversal skips, each with the name of its form.
uncoveredPluses :: [(String, Occurrence)]
uncoveredPluses =
    [("the builder of a pattern synonym", operatorAt "Synonym.hs" PlusToMinus 8 19)]

-- | The plus signs of 'unrepresentable' before and after the one at line 0, which the plugin would accept on their own.
zeroLineNeighbours :: [Occurrence]
zeroLineNeighbours = [operatorAt "ZeroLine.hs" PlusToMinus 4 14, operatorAt "ZeroLine.hs" PlusToMinus 12 13]

-- | The site of 'traced' in the function that the program calls once.
tracedTaken :: Site
tracedTaken = Site "the plus sign of the called function" PlusToMinus (operatorAt "Traced.hs" PlusToMinus 4 13) ("taken" :| []) [(0, "taken: 40")]

-- | The site of 'traced' in the branch that the program takes.
tracedBranch :: Site
tracedBranch = Site "the minus sign of the branch that the run takes" MinusToPlus (operatorAt "Traced.hs" MinusToPlus 7 30) ("branched" :| []) [(1, "branched: 6")]

-- | The site of 'traced' in the function that the program calls a thousand and one times.
tracedRepeated :: Site
tracedRepeated =
    Site
        "the plus sign of the function that the run calls a thousand and one times"
        PlusToMinus
        (operatorAt "Traced.hs" PlusToMinus 13 16)
        ("repeated" :| [])
        [(2, "repeated once: -3"), (3, "repeated many: 497500")]

-- | The final statement folds a thousand consecutive machine integers.
tracedSum :: Site
tracedSum = Site "the sum in the last do statement" variant (operatorAt "Main.hs" variant 34 42) ("exercise" :| []) [(3, "repeated many: 0")]
  where
    variant = Swap "fold-monoid" "sum-to-product" "sum" "product"

-- | The plus sign of 'traced' in the branch that the program never takes.
untakenBranchPlus :: Occurrence
untakenBranchPlus = operatorAt "Traced.hs" PlusToMinus 7 41

-- | The minus sign of 'traced' in the function that the program never calls.
neverCalledMinus :: Occurrence
neverCalledMinus = operatorAt "Traced.hs" MinusToPlus 10 19

-- | The site of 'traced' at 'untakenBranchPlus', whose activation changes no line, since the run never takes its branch.
untakenBranchSite :: Site
untakenBranchSite = Site "the plus sign of the branch that the run never takes" PlusToMinus untakenBranchPlus ("branched" :| []) []

-- | The site of 'traced' at 'neverCalledMinus', whose activation changes no line, since the run never calls its function.
neverCalledSite :: Site
neverCalledSite = Site "the minus sign of the function that the run never calls" MinusToPlus neverCalledMinus ("neverCalled" :| []) []

-- | The site of 'laziness' whose mutant forces the operand that the original ignores, so the report of its value names the exception of @undefined@.
ignoringSite :: Site
ignoringSite =
    Site
        "the plus sign that ignores its right operand"
        PlusToMinus
        (operatorAt "Lazy.hs" PlusToMinus 15 16)
        ("ignoring" :| [])
        [(0, "ignoring: threw ErrorCall: Prelude.undefined")]

-- | The site of 'laziness' whose original divides by zero, while its mutant divides by six.
dividedSite :: Site
dividedSite = Site "the minus sign whose original divides by zero" MinusToPlus (operatorAt "Lazy.hs" MinusToPlus 18 26) ("divided" :| []) [(1, "divided: 1")]

lazySites :: [Site]
lazySites =
    [ Site "the subtraction in the unused Num method" MinusToPlus (operatorAt "Lazy.hs" MinusToPlus 8 31) ("instance Num Lazy" :| ["-"]) []
    , ignoringSite
    , Site "division by zero" infixDivision (operatorAt "Lazy.hs" infixDivision 18 17) ("divided" :| []) []
    , dividedSite
    ]

-- | The site of 'absorbed', which the plugin leaves unswitched when it can't check the source file again.
absorbedSite :: Site
absorbedSite = Site "the plus sign" PlusToMinus (operatorAt "Absorbed.hs" PlusToMinus 4 21) ("absorbedSum" :| []) [(0, "absorbed sum: 1")]

-- | The plus sign of the right section in 'rejections'.
rightSectionPlus :: Occurrence
rightSectionPlus = operatorAt "RightSection.hs" PlusToMinus 4 21

{- | The plus sign in 'rejections' after a line pragma that names the module's own file by another spelling and a line beyond its end.
GHC reports it at line 200, which the file doesn't have, so its span covers no text.
-}
beyondFilePlus :: Occurrence
beyondFilePlus = Occurrence "SameFile.hs" 200 18 19 ""

{- | The plus sign in 'rejections' after a line pragma that names the module's own file by another spelling and its first line.
GHC reports it at line 1 and column 19 of the file, where the letter @e@ stands.
-}
shiftedPlus :: Occurrence
shiftedPlus = Occurrence "SameFile.hs" 1 19 20 "e"

-- | The use of the module's own operator named @+@ in 'notCandidates'.
ownPlus :: Occurrence
ownPlus = operatorAt "OwnPlus.hs" PlusToMinus 9 16

{- | The plus sign after the line pragma of 'rejections', at the line and the columns that GHC reported for it in the file that the pragma names.
Its physical position in @OtherFile.hs@ is line 7 and column 19.
-}
afterPragmaPlus :: Occurrence
afterPragmaPlus = Occurrence "other.hs" 101 19 20 ""

-- | The plus sign of the module of 'notCandidates' that the sessions of the tests of candidates leave out of the mutable set.
outsidePlus :: Occurrence
outsidePlus = operatorAt "Outside.hs" PlusToMinus 4 20

-- | The site at 'outsidePlus', which a session that makes every module of 'notCandidates' mutable accepts.
outsideSite :: Site
outsideSite = Site "the plus sign of the module that the other sessions leave immutable" PlusToMinus outsidePlus ("outsideSum" :| []) [(3, "outside sum: -1")]

{- | The candidates that the manifest of each module of 'rejections' lists as rejected, with the module's file.
Each has the variant, the occurrence, the original text, the replacement if any, the reason, and the detail.
-}
rejectedCandidates :: [(FilePath, [IO RejectedCandidate])]
rejectedCandidates =
    [ ("OtherFile.hs", [rejectedCandidate PlusToMinus afterPragmaPlus "" Nothing OtherFile "other.hs"])
    , ("RightSection.hs", [rejectedCandidate PlusToMinus rightSectionPlus "+" (Just "-") ReplacementReadsDifferently "section"])
    , ("SameFile.hs", [rejectedCandidate PlusToMinus beyondFilePlus "" Nothing SpanTextMismatch "", rejectedCandidate PlusToMinus shiftedPlus "e" Nothing SpanTextMismatch ""])
    , ("TextMismatch.hs", [rejectedCandidate PlusToMinus (Occurrence "TextMismatch.hs" 28 13 20 "(Add.+)") "(Add.+)" (Just "(Add.-)") ReplacementNotInScope ""])
    ]

-- | The plus sign of 'collision' that stays in its place while a line pragma moves a later sign onto it.
earlySite :: Site
earlySite = Site "the plus sign in its place onto which a later sign is moved" PlusToMinus (operatorAt "Collision.hs" PlusToMinus 4 15) ("early" :| []) [(0, "early: -1")]

-- | The plus sign of 'collision' that stays in its place while a line pragma moves an earlier sign onto it.
afterSite :: Site
afterSite = Site "the plus sign in its place onto which an earlier sign is moved" PlusToMinus (operatorAt "Collision.hs" PlusToMinus 10 15) ("after" :| []) [(3, "after: -1")]

{- | The plus sign of 'collision' that a line pragma moves onto a plus sign inside a string, which is no candidate.
GHC reports it at the string's sign, so the text at its span is the operator while the occurrence stands two lines further down.
-}
movedPlus :: Occurrence
movedPlus = operatorAt "Displaced.hs" PlusToMinus 3 17

-- | The sites of 'positions', each at the column that GHC reported for it in the first experiment of this unit.
positionSites :: [Site]
positionSites =
    [ Site "the plus sign after a tab" PlusToMinus (operatorAt "Tabs.hs" PlusToMinus 4 17) ("t1" :| []) [(0, "t1: -1")]
    , Site "the plus sign between tabs after a tab at the start of the right-hand side" PlusToMinus (operatorAt "Tabs.hs" PlusToMinus 7 25) ("t3" :| []) [(1, "t3: -1")]
    , Site "the plus sign after two tabs inside parentheses" PlusToMinus (operatorAt "Tabs.hs" PlusToMinus 10 28) ("t5" :| []) [(2, "t5: -1")]
    , Site "the plus sign before a tab" PlusToMinus (operatorAt "Tabs.hs" PlusToMinus 13 12) ("t6" :| []) [(3, "t6: 6")]
    , Site "the plus sign after a tab later on its line" PlusToMinus (operatorAt "Tabs.hs" PlusToMinus 13 19) ("t6" :| []) [(3, "t6: 8")]
    , Site "the plus sign of a file with a byte order mark" PlusToMinus (operatorAt "Bom.hs" PlusToMinus 4 9) ("f" :| []) [(4, "marked: 0")]
    , Site "the plus sign after a letter beyond ASCII" PlusToMinus (operatorAt "NonAscii.hs" PlusToMinus 8 10) ("m1" :| []) [(5, "m1: 0")]
    , Site "the plus sign after a letter beyond the Basic Multilingual Plane" PlusToMinus (operatorAt "NonAscii.hs" PlusToMinus 11 10) ("m3" :| []) [(6, "m3: 1")]
    , Site "the plus sign after a string of emoji" PlusToMinus (operatorAt "NonAscii.hs" PlusToMinus 14 20) ("m4" :| []) [(7, "m4: -1")]
    , Site "the plus sign after a string with a combining mark" PlusToMinus (operatorAt "NonAscii.hs" PlusToMinus 17 22) ("m5" :| []) [(8, "m5: 0")]
    ]

-- | The accepted site of 'scope' whose replacement an explicit import list of the Prelude names.
listedSite :: Site
listedSite = Site "the plus sign whose replacement an explicit import list names" PlusToMinus (operatorAt "Listed.hs" PlusToMinus 6 19) ("listedSum" :| []) [(0, "listed: -1")]

-- | The accepted site of 'scope' whose replacement another module re-exports from the Prelude.
reexportedSite :: Site
reexportedSite = Site "the plus sign whose replacement another module re-exports" PlusToMinus (operatorAt "Reexported.hs" PlusToMinus 7 23) ("reexportedSum" :| []) [(1, "reexported: -1")]

{- | The accepted site of 'scope' in a module that imports another module's minus sign qualified alone.
The unqualified spelling there resolves to the method of @Num@ alone, so a check that also counted qualified names would reject the site.
-}
qualifiedSite :: Site
qualifiedSite = Site "the plus sign whose replacement another module offers only qualified" PlusToMinus (operatorAt "Qualified.hs" PlusToMinus 6 22) ("qualifiedSum" :| []) [(7, "qualified: -1")]

-- | The accepted site of 'scope' in a module whose record field has the spelling @-.@, so no field selector has the replacement's spelling.
dashFieldSite :: Site
dashFieldSite = Site "the plus sign beside a field selector spelled differently" PlusToMinus (operatorAt "DashField.hs" PlusToMinus 6 17) ("dashSum" :| []) [(13, "dash field: -1")]

-- | The accepted site of 'scope' in a module whose field @-@ has no selector function under @NoFieldSelectors@.
quietFieldSite :: Site
quietFieldSite = Site "the plus sign beside a field without a selector function" PlusToMinus (operatorAt "NoSelector.hs" PlusToMinus 8 18) ("quietSum" :| []) [(14, "no selector: -1")]

{- | The plus signs of 'scope' whose replacement's spelling resolves to no entity, to another entity, or to two, each with the detail of its rejection.
Two of them stand beside a record field @-@ whose selector function a module declares or imports, so the selector counts as an entity.
The detail names the modules that define the entities found, in ascending order and joined by a comma and a space, and it's empty when there's none.
-}
outOfScopePluses :: [(Occurrence, Text)]
outOfScopePluses =
    [ (operatorAt "Both.hs" PlusToMinus 6 17, "GHC.Internal.Num, Ops")
    , (operatorAt "Hidden.hs" PlusToMinus 6 19, "")
    , (operatorAt "Imported.hs" PlusToMinus 7 21, "Ops")
    , (operatorAt "NoPrelude.hs" PlusToMinus 8 22, "")
    , (operatorAt "Own.hs" PlusToMinus 9 16, "Own")
    , (operatorAt "Selector.hs" PlusToMinus 6 21, "GHC.Internal.Num, Selector")
    , (operatorAt "SelectorUser.hs" PlusToMinus 6 25, "GHC.Internal.Num, Selector")
    ]

{- | The minus sign of 'scope' in a module that hides the plus sign, the replacement of its variant.
Its candidate gets @replacement-not-in-scope@ with an empty detail, so a check that looked at the minus sign's spelling alone would keep it.
-}
hiddenPlusMinus :: Occurrence
hiddenPlusMinus = operatorAt "HiddenPlus.hs" MinusToPlus 6 26

{- | The plus signs of 'scope' that fail two checks at once, each with the reason of the check that runs first.
The right section's module hides the replacement, and the right section's check runs before the scope check.
The argument binds the replacement that its module hides, and the scope check runs before the check of the declaration's bindings.
-}
orderPluses :: [(Occurrence, RejectionReason, Text)]
orderPluses = [(operatorAt "RightHidden.hs" PlusToMinus 6 22, ReplacementReadsDifferently, "section"), (operatorAt "ShadowedHidden.hs" PlusToMinus 6 28, ReplacementNotInScope, "")]

-- | The candidates of 'orderPluses' as their manifests list them, each with the operator as the original, the replacement's text as the replacement, and its detail.
orderCandidates :: [(FilePath, [IO RejectedCandidate])]
orderCandidates = [(occurrenceFile occurrence, [rejectedCandidate PlusToMinus occurrence "+" (Just "-") reason detail]) | (occurrence, reason, detail) <- orderPluses]

-- | The candidates that the manifest of each module of 'scope' lists as @replacement-not-in-scope@, with the operator as the original and the replacement's text as the replacement.
outOfScopeCandidates :: [(FilePath, [IO RejectedCandidate])]
outOfScopeCandidates =
    [ (occurrenceFile occurrence, [rejectedCandidate PlusToMinus occurrence "+" (Just "-") ReplacementNotInScope detail])
    | (occurrence, detail) <- outOfScopePluses
    ]

-- | The accepted site of 'shadowing' in a declaration that binds nothing with the replacement's spelling.
untouchedSite :: Site
untouchedSite = Site "the plus sign of a declaration that binds no minus sign" PlusToMinus (operatorAt "Shadowing.hs" PlusToMinus 97 19) ("untouched" :| []) [(0, "untouched: -1")]

-- | The accepted site of 'shadowing' in a declaration that binds another operator.
otherOperatorSite :: Site
otherOperatorSite = Site "the plus sign of a declaration that binds another operator" PlusToMinus (operatorAt "Shadowing.hs" PlusToMinus 92 23) ("otherOperator" :| []) [(1, "other operator: -1")]

{- | The plus signs of 'shadowing' whose declarations bind the spelling @-@, in the order of the source.
The bindings of the argument, the lambda, the alternative, both @let@ bindings, both @where@ bindings, the wildcard, and the pun cover their signs.
The patched source would call the local binding at those nine, and a patched copy printed another line than the mutant at each.
-}
shadowedPluses :: [Occurrence]
shadowedPluses =
    [ operatorAt "Shadowing.hs" PlusToMinus line column
    | (line, column) <- [(26, 22), (29, 24), (33, 19), (37, 42), (40, 69), (43, 23), (48, 22), (53, 22), (61, 18), (69, 19), (77, 19), (83, 33), (86, 36), (89, 34)]
    ]

{- | The plus sign of 'shadowing' in a @where@ binding that binds nothing, while the argument of its top-level declaration binds the minus sign.
A check of the innermost enclosing declaration alone would keep it.
-}
nestedPlus :: Occurrence
nestedPlus = operatorAt "Nested.hs" PlusToMinus 6 12

{- | The minus sign of 'shadowing' whose top-level declaration binds the plus sign, its replacement, as an argument.
A check that looked for the minus sign's spelling alone would keep it.
-}
plusArgumentMinus :: Occurrence
plusArgumentMinus = operatorAt "Nested.hs" MinusToPlus 9 26

{- | The accepted site of 'shadowing' in a declaration that names its module's field @-@ in a record pattern under @NoFieldSelectors@.
The field's name there is a use of an entity of the module and binds nothing, so the declaration binds no minus sign.
-}
ownFieldSite :: Site
ownFieldSite = Site "the plus sign beside a record pattern that names the module's field spelled like the replacement" PlusToMinus (operatorAt "OwnField.hs" PlusToMinus 9 35) ("fieldSum" :| []) [(18, "own field: 0")]

{- | The plus sign of 'shadowing' in one of two mutually recursive declarations without type signatures, whose other member binds the minus sign.
GHC types the two as one element of the bindings, so they count as one declaration, and the rule rejects the sign although the binding doesn't cover it.
-}
mutualPlus :: Occurrence
mutualPlus = operatorAt "Mutual.hs" PlusToMinus 3 25

scopeSites :: [Site]
scopeSites =
    [ listedSite
    , reexportedSite
    , qualifiedSite
    , dashFieldSite
    , quietFieldSite
    , maximumOfTwo "Main.hs" ("main" :| []) 32 55 []
    , maximumOfTwo "Ops.hs" ("-" :| []) 6 9 []
    ]

shadowingSites :: [Site]
shadowingSites =
    [(negated "Shadowing.hs" "helper" 65 47 "True" []){siteDeclarationPath = "letGuard" :| ["helper"]}, negated "Shadowing.hs" "branch" 89 22 "flag" [(15, "branch: 4")], negated "Mutual.hs" "first" 3 16 "b" [(19, "mutual: 3")]]
        <> [ untouchedSite
           , otherOperatorSite
           , ownFieldSite
           , mainBoolean 28 38 trueToFalse [(15, "branch: 4")]
           , mainBoolean 32 48 trueToFalse []
           , booleanSite "Mutual.hs" ("second" :| []) 5 52 trueToFalse []
           , maximumOfTwo "Main.hs" ("main" :| []) 31 49 [(18, "own field: 0")]
           , maximumOfTwo "Mutual.hs" ("second" :| ["-"]) 5 22 []
           ]
        <> [maximumOfTwo "Main.hs" ("main" :| []) line column [] | (line, column) <- [(15, 42), (16, 38), (17, 54), (26, 47), (27, 37), (29, 38), (30, 51)]]
        <> [ maximumOfTwo "Shadowing.hs" binding line column []
           | (binding, line, column) <-
                [ ("letPattern" :| ["-"], 40, 34)
                , ("wherePattern" :| ["-"], 50, 17)
                , ("patternGuard" :| ["helper"], 57, 29)
                , ("letGuard" :| ["helper", "-"], 65, 21)
                , ("statement" :| ["helper"], 73, 22)
                , ("generator" :| ["helper"], 80, 27)
                , ("branch" :| ["-"], 89, 53)
                ]
           ]

-- | The rejected candidates of 'shadowing' as their manifests list them.
shadowedCandidates :: [(FilePath, [IO RejectedCandidate])]
shadowedCandidates =
    [ ("Shadowing.hs", guardRefusal "Shadowing.hs" 58 11 "otherwise" : guardRefusal "Shadowing.hs" 66 11 "otherwise" : patternCoverageRejection "Shadowing.hs" 65 47 trueToFalse : [rejectedCandidate PlusToMinus occurrence "+" (Just "-") ReplacementShadowed "" | occurrence <- shadowedPluses])
    , ("Nested.hs", [rejectedCandidate PlusToMinus nestedPlus "+" (Just "-") ReplacementShadowed "", rejectedCandidate MinusToPlus plusArgumentMinus "-" (Just "+") ReplacementShadowed ""])
    , ("Mutual.hs", [rejectedCandidate PlusToMinus mutualPlus "+" (Just "-") ReplacementShadowed ""])
    ]

{- | A program whose plus signs stand right before their right operand under @LexicalNegation@ or @NegativeLiterals@.
The patched minus sign there would read as a prefix negation or as a negative literal, and the patched copy wouldn't build.
Controls keep their mutants: the same tight forms without the extensions, spaced forms under them, and signs before a tab and at the end of a line.
Under @LexicalNegation@, a sign without a space on either side and the plus sign of a right section stand as well.
A sign in a module that hides the minus sign stands beside them.
Under @LexicalNegation@, a spaced right section, a left section, and a tight minus sign keep their mutants.
Under @NegativeLiterals@ alone, a left section and a tight sign before a variable keep theirs.
Two modules end the sign's line with a carriage return and a line feed.
A file of git attributes beside them unsets @text@ for both, so a checkout keeps those bytes.
-}
negation :: Program
negation =
    Program
        { programDirectory = "fixtures/switch/negation"
        , programModules = ["BothExtensions.hs", "CarriageLiterals.hs", "CarriageReturn.hs", "DisplacedSection.hs", "HiddenNegation.hs", "Lexical.hs", "LiteralSections.hs", "Literals.hs", "Main.hs", "Plain.hs", "Sections.hs"]
        , programBaseline =
            [ "spaced: 7"
            , "line end: 7"
            , "tabbed: 7"
            , "spaced literal: 4"
            , "plain tight: 7"
            , "plain literal: 4"
            , "tight: 7"
            , "joined: 7"
            , "tight section: [2,3]"
            , "tight literal: 4"
            , "hidden tight: 7"
            , "spaced section: [2,3]"
            , "tight left: [11,12]"
            , "tight minus: -1"
            , "literal left: [11,12]"
            , "literal tight: 7"
            , "carriage: 7"
            , "carriage literal: 4"
            , "both tight: 7"
            , "both literal: 4"
            , "both section: [2,3]"
            , "both spaced: [2,3]"
            , "both left: [11,12]"
            , "both minus: -1"
            , "literal section: [2,3]"
            , "shifted section: [2,3]"
            , "note: abcdefghijklmn+1"
            , "joined literal: 8"
            , "commented left: [11,12]"
            ]
        }

-- | The accepted site of 'negation' whose plus sign stands before a space under @LexicalNegation@.
spacedSite :: Site
spacedSite = Site "the plus sign before a space under LexicalNegation" PlusToMinus (operatorAt "Lexical.hs" PlusToMinus 9 16) ("spaced" :| []) [(0, "spaced: -1")]

-- | The accepted sites of 'negation': a space, a tab, or the end of the line after the sign under the extensions, and tight signs without them.
negationSites :: [Site]
negationSites =
    [ spacedSite
    , Site "joined operands under LexicalNegation" PlusToMinus (operatorAt "Lexical.hs" PlusToMinus 12 15) ("joined" :| []) [(7, "joined: -1")]
    , Site "joined literal under both extensions" PlusToMinus (operatorAt "BothExtensions.hs" PlusToMinus 10 18) ("bothLiteral" :| []) [(19, "both literal: 2")]
    , Site "joined literal under NegativeLiterals" PlusToMinus (operatorAt "Literals.hs" PlusToMinus 12 20) ("joinedLiteral" :| []) [(27, "joined literal: 6")]
    , Site "comment after a left section operator" PlusToMinus (operatorAt "Sections.hs" PlusToMinus 15 25) ("commentedLeft" :| []) [(28, "commented left: [9,8]")]
    , Site "the plus sign at the end of its line under LexicalNegation" PlusToMinus (operatorAt "Lexical.hs" PlusToMinus 15 17) ("lineEnd" :| []) [(1, "line end: -1")]
    , Site "the plus sign before a tab under LexicalNegation" PlusToMinus (operatorAt "Lexical.hs" PlusToMinus 19 16) ("tabbed" :| []) [(2, "tabbed: -1")]
    , Site "the plus sign before a space and a literal under NegativeLiterals" PlusToMinus (operatorAt "Literals.hs" PlusToMinus 9 21) ("spacedLiteral" :| []) [(3, "spaced literal: 2")]
    , Site "the plus sign right before a variable without the extensions" PlusToMinus (operatorAt "Plain.hs" PlusToMinus 4 20) ("plainTight" :| []) [(4, "plain tight: -1")]
    , Site "the plus sign right before a literal without the extensions" PlusToMinus (operatorAt "Plain.hs" PlusToMinus 7 20) ("plainLiteral" :| []) [(5, "plain literal: 2")]
    , Site "the plus sign of a spaced right section under LexicalNegation" PlusToMinus (operatorAt "Sections.hs" PlusToMinus 6 22) ("spacedSection" :| []) [(11, "spaced section: [0,1]")]
    , Site "the plus sign of a left section before its closing parenthesis under LexicalNegation" PlusToMinus (operatorAt "Sections.hs" PlusToMinus 9 21) ("tightLeft" :| []) [(12, "tight left: [9,8]")]
    , Site "the tight minus sign under LexicalNegation, whose replacement is no minus sign" MinusToPlus (operatorAt "Sections.hs" MinusToPlus 12 19) ("tightMinus" :| []) [(13, "tight minus: 7")]
    , Site "the plus sign of a left section before its closing parenthesis under NegativeLiterals" PlusToMinus (operatorAt "LiteralSections.hs" PlusToMinus 6 23) ("literalLeft" :| []) [(14, "literal left: [9,8]")]
    , Site "the plus sign right before a variable under NegativeLiterals alone" PlusToMinus (operatorAt "LiteralSections.hs" PlusToMinus 9 22) ("literalTight" :| []) [(15, "literal tight: -1")]
    , Site "the plus sign before a carriage return and a line feed under LexicalNegation" PlusToMinus (operatorAt "CarriageReturn.hs" PlusToMinus 6 18) ("carriage" :| []) [(16, "carriage: -1")]
    , Site "the plus sign before a carriage return and a line feed under NegativeLiterals" PlusToMinus (operatorAt "CarriageLiterals.hs" PlusToMinus 6 23) ("carriageLiteral" :| []) [(17, "carriage literal: 2")]
    , Site "the plus sign of a spaced right section under both extensions" PlusToMinus (operatorAt "BothExtensions.hs" PlusToMinus 16 19) ("bothSpaced" :| []) [(21, "both spaced: [0,1]")]
    , Site "the plus sign of a left section under both extensions" PlusToMinus (operatorAt "BothExtensions.hs" PlusToMinus 19 20) ("bothLeft" :| []) [(22, "both left: [9,8]")]
    , Site "the tight minus sign under both extensions" MinusToPlus (operatorAt "BothExtensions.hs" MinusToPlus 22 18) ("bothMinus" :| []) [(23, "both minus: 7")]
    ]

{- | The plus signs of 'negation' that get @replacement-reads-differently@, each with its detail, in the order of the sources.
Each gets @negation@, the tight right section's sign as well, since the check of the right section applies only without @LexicalNegation@.
The sign in the module that hides the minus sign gets @negation@, since the reading runs before the scope check.
-}
negationPluses :: [(Occurrence, Text)]
negationPluses =
    [ (operatorAt "BothExtensions.hs" PlusToMinus 7 19, "negation")
    , (operatorAt "BothExtensions.hs" PlusToMinus 13 20, "negation")
    , (operatorAt "HiddenNegation.hs" PlusToMinus 8 21, "negation")
    , (operatorAt "LiteralSections.hs" PlusToMinus 12 23, "section")
    , (operatorAt "Lexical.hs" PlusToMinus 6 15, "negation")
    , (operatorAt "Lexical.hs" PlusToMinus 22 21, "negation")
    , (operatorAt "Literals.hs" PlusToMinus 6 20, "negation")
    ]

{- | The plus sign of a tight right section that a line pragma in a module under @NegativeLiterals@ moves onto a plus sign inside a string.
It fails the place, the right section's check, and the negation rule, and the place decides, so it gets @displaced@.
-}
displacedSectionPlus :: Occurrence
displacedSectionPlus = operatorAt "DisplacedSection.hs" PlusToMinus 6 23

{- | The candidates of 'negationPluses' as their manifests list them, with the operator as the original and the replacement's text as the replacement.
The moved sign of 'displacedSectionPlus' has no replacement.
-}
negationCandidates :: [(FilePath, [IO RejectedCandidate])]
negationCandidates =
    [ (file, [rejectedCandidate PlusToMinus occurrence "+" (Just "-") ReplacementReadsDifferently detail | (occurrence, detail) <- negationPluses, occurrenceFile occurrence == file])
    | file <- ["BothExtensions.hs", "HiddenNegation.hs", "Lexical.hs", "LiteralSections.hs", "Literals.hs"]
    ]
        <> [("DisplacedSection.hs", [rejectedCandidate PlusToMinus displacedSectionPlus "+" Nothing SpanTextMismatch "displaced"])]

{- | A program with plus signs at @Int@, at @Double@, and at a polymorphic type with a dictionary, and a minus sign at @Int@.
With the product's catalog, all four are mutants, and the test catalogs reject the plus signs through validation.
-}
validation :: Program
validation =
    Program
        { programDirectory = "fixtures/switch/validation"
        , programModules = ["Main.hs", "Validation.hs"]
        , programBaseline = ["int: 7", "double: 3.5", "any: 7", "difference: -1"]
        }

-- | The minus sign of 'validation', which stays a mutant of the product's @minus-to-plus@ in every catalog of the tests.
differenceSite :: Site
differenceSite = Site "the minus sign at Int" MinusToPlus (operatorAt "Validation.hs" MinusToPlus 13 20) ("difference" :| []) [(3, "difference: 7")]

-- | The sites of 'validation' under the product's catalog.
validationSites :: [Site]
validationSites =
    [ Site "the plus sign at Int" PlusToMinus (operatorAt "Validation.hs" PlusToMinus 4 15) ("atInt" :| []) [(0, "int: -1")]
    , Site "the plus sign at Double" PlusToMinus (operatorAt "Validation.hs" PlusToMinus 7 18) ("atDouble" :| []) [(1, "double: -0.5")]
    , Site "the plus sign at a polymorphic type with a dictionary" PlusToMinus (operatorAt "Validation.hs" PlusToMinus 10 15) ("atAny" :| []) [(2, "any: -1")]
    , differenceSite
    ]

-- | The plus signs of 'validation', in the order of the source.
validationPluses :: [Occurrence]
validationPluses = [operatorAt "Validation.hs" PlusToMinus line column | (line, column) <- [(4, 15), (7, 18), (10, 15)]]

{- | The candidates that the manifest of 'validation' lists under a test catalog with this variant for the plus sign, each with this reason.
Their detail is empty.
-}
validatedCandidates :: Variant -> RejectionReason -> [(FilePath, [IO RejectedCandidate])]
validatedCandidates variant reason = [("Validation.hs", [rejectedCandidate variant occurrence "+" (Just (replacement variant)) reason "" | occurrence <- validationPluses])]

-- | The product's catalog with @plus-to-negate@ in place of its variant for the plus sign.
negateCatalog :: Catalog
negateCatalog = replacingPlus "plus-to-negate" (variable gHC_INTERNAL_NUM "negate")

-- | The product's catalog with @plus-to-divide@ in place of its variant for the plus sign.
divideCatalog :: Catalog
divideCatalog = replacingPlus "plus-to-divide" (variable gHC_INTERNAL_REAL "/")

{- | The product's catalog with @plus-to-conversion@ in place of its variant for the plus sign.
The replacement @fromIntegral@ takes two type arguments, so it can't take the dictionary that follows the one type argument of a plus sign.
Under @-Widentities@, the desugarer asks for the type of that application and panics.
-}
conversionCatalog :: Catalog
conversionCatalog = replacingPlus "plus-to-conversion" (variable gHC_INTERNAL_REAL "fromIntegral")

-- | Two valid replacements and an ill-typed replacement for the same plus sign.
timesCatalog :: Catalog
timesCatalog =
    arithmeticCatalog
        { catalogOperator = "renamed-operator"
        , catalogVariants =
            [ CatalogVariant "plus-to-times" (variable gHC_INTERNAL_NUM "+") (variable gHC_INTERNAL_NUM "*")
            , CatalogVariant "plus-to-negate" (variable gHC_INTERNAL_NUM "+") (variable gHC_INTERNAL_NUM "negate")
            ]
                <> catalogVariants arithmeticCatalog
                <> [CatalogVariant "plus-to-times" (variable gHC_INTERNAL_NUM "+") (variable gHC_INTERNAL_NUM "*")]
        }

-- | The sites of 'validation' under 'timesCatalog'.
timesSites :: [Site]
timesSites =
    [ Site "the plus sign at Int under the renamed catalog" PlusToTimes (operatorAt "Validation.hs" PlusToTimes 4 15) ("atInt" :| []) [(0, "int: 12")]
    , Site "the plus sign at Double under the renamed catalog" PlusToTimes (operatorAt "Validation.hs" PlusToTimes 7 18) ("atDouble" :| []) [(1, "double: 3.0")]
    , Site "the plus sign at a polymorphic type under the renamed catalog" PlusToTimes (operatorAt "Validation.hs" PlusToTimes 10 15) ("atAny" :| []) [(2, "any: 12")]
    , Site "the minus sign at Int under the renamed catalog" RenamedMinusToPlus (operatorAt "Validation.hs" RenamedMinusToPlus 13 20) ("difference" :| []) [(3, "difference: 7")]
    ]
        <> [site{siteVariant = Swap "renamed-operator" "plus-to-minus" "+" "-"} | site <- validationSites, siteVariant site == PlusToMinus]

-- | The product's catalog whose variant for the plus sign has this name and this replacement, beside the product's @minus-to-plus@.
replacingPlus :: Text -> CatalogName -> Catalog
replacingPlus name method =
    arithmeticCatalog
        { catalogVariants =
            [ if catalogOccurrence (variantOriginal variant) == mkVarOcc "+" then variant{variantId = name, variantReplacement = method} else variant
            | variant <- catalogVariants arithmeticCatalog
            ]
        }

-- | The control site in the module without the C preprocessor.
keptSite :: Site
keptSite = Site "the plus sign of the module without the C preprocessor" PlusToMinus (operatorAt "Kept.hs" PlusToMinus 4 15) ("addTo" :| []) [(3, "kept: -1")]

-- | The plus signs of 'preprocessed' in the modules under the C preprocessor, the operator of a right section among them.
preprocessedPluses :: [Occurrence]
preprocessedPluses = [operatorAt "Macro.hs" PlusToMinus 26 13, operatorAt "NoMacro.hs" PlusToMinus 8 12]

cppOperandSites :: [Site]
cppOperandSites =
    [ Site "the addition after an expanded operand" PlusToMinus (operatorAt "Macro.hs" PlusToMinus 7 15) ("shiftBy" :| []) [(2, "shifted: 1")]
    , Site "the addition before an expanded operand" PlusToMinus (operatorAt "Macro.hs" PlusToMinus 23 17) ("addOffset" :| []) [(4, "offset: -1")]
    ]

cppSite :: Site
cppSite = Site "the written plus under CPP" PlusToMinus (operatorAt "NoMacro.hs" PlusToMinus 5 15) ("sumOf" :| []) [(0, "sum: -1")]

{- | The candidates that the manifest of each module of 'preprocessed' under the C preprocessor lists as rejected, with the module's file.
Each has the text @+@ at its span as its original and no replacement when preprocessing obscures the source line.
-}
preprocessedCandidates :: [(FilePath, [IO RejectedCandidate])]
preprocessedCandidates =
    [ ("Macro.hs", [rejectedCandidate foldVariant (operatorAt "Macro.hs" foldVariant 12 16) "sum" (Just "product") SpanTextMismatch "preprocessed replacement", rejectedCandidate foldVariant (operatorAt "Macro.hs" foldVariant 18 16) "sum" (Just "product") SpanTextMismatch "preprocessed replacement", rejectedCandidate PlusToMinus (operatorAt "Macro.hs" PlusToMinus 26 13) "+" Nothing SpanTextMismatch "preprocessed"])
    , ("NoMacro.hs", [rejectedCandidate PlusToMinus (operatorAt "NoMacro.hs" PlusToMinus 8 12) "+" (Just "-") ReplacementReadsDifferently "section"])
    ]

foldVariant :: Variant
foldVariant = Swap "fold-monoid" "sum-to-product" "sum" "product"

{- | The candidates that the manifest of each module of the programs with moved occurrences lists as rejected, with the module's file.
A moved plus sign has the span of the occurrence in whose place GHC reports it, the text @+@ there as its original, and no replacement.
-}
displacedCandidates :: [(FilePath, [IO RejectedCandidate])]
displacedCandidates =
    [ ("Collision.hs", [displaced (operatorAt "Collision.hs" PlusToMinus 4 15), displaced (operatorAt "Collision.hs" PlusToMinus 10 15)])
    , ("Displaced.hs", [displaced movedPlus])
    ]
  where
    displaced :: Occurrence -> IO RejectedCandidate
    displaced occurrence = rejectedCandidate PlusToMinus occurrence "+" Nothing SpanTextMismatch "displaced"

-- | A module of a program with the accepted sites and the rejected candidates that its manifest lists when a session makes every module of the program mutable.
type ExpectedModule :: Type
data ExpectedModule = ExpectedModule
    { expectedFile :: FilePath
    , expectedSites :: [Site]
    , expectedRejected :: [IO RejectedCandidate]
    }

-- | A program that the sweeps compile with every module of it mutable.
type SweptProgram :: Type
data SweptProgram = SweptProgram
    { sweptProgram :: Program
    , sweptCatalog :: Maybe (String, Catalog)
    -- ^ The name and the catalog that the plugin takes in place of the product's, or nothing for the product's catalog.
    , sweptModules :: Maybe [ExpectedModule]
    -- ^ What the manifest of each module lists, or nothing for a program whose module records @internal-error@ with a detail that no test fixes.
    }

operations :: Program
operations = Program "fixtures/switch/operators" ["Operations.hs", "Main.hs"] ["True", "False", "True", "False", "False", "True", "False", "True", "True", "exception", "True", "True", "False", "True", "True", "False", "0", "1", "9", "24", "True", "False", "True", "exception", "[False,False,False,False]"]

integralDivision :: Program
integralDivision =
    Program
        "fixtures/switch/integral-division"
        ["Main.hs"]
        ["[-3,-3,2,2]", "[2,-2,-1,1]", "[-2,-2,2,2]", "[-1,1,-1,1]", "Left arithmetic overflow", "Right 0", "Left arithmetic overflow", "Right 0", "(2,7)"]

infixDivision :: Variant
infixDivision = Swap "integral-division" "div-to-mod" "`div`" "`mod`"

divisionSites :: [Site]
divisionSites =
    [ site "floored" infixDivision 8 17 [(0, "[2,-2,-1,1]"), (4, "Right 0")]
    , site "modulo" (Swap "integral-division" "mod-to-div" "P.mod" "P.div") 9 10 [(1, "[-3,-3,2,2]"), (5, "Left arithmetic overflow")]
    , site "truncated" (Swap "integral-division" "quot-to-rem" "`quot`" "`rem`") 10 18 [(2, "[-1,1,-1,1]"), (6, "Right 0")]
    , site "remainderOf" (Swap "integral-division" "rem-to-quot" "`P.rem`" "`P.quot`") 11 22 [(3, "[-2,-2,2,2]"), (7, "Left arithmetic overflow")]
    , site "overflow" (Swap "extremum" "min-bound-to-max-bound" "minBound" "maxBound") 19 40 [(4, quotient), (6, quotient)]
    ]
  where
    site name variant line column = Site (Text.unpack name) variant (operatorAt "Main.hs" variant line column) (name :| [])
    quotient = show (Right (negate (maxBound :: Int)) :: Either () Int)

shadowedDivision :: Occurrence
shadowedDivision = operatorAt "Main.hs" infixDivision 14 27

visibleApplications :: Program
visibleApplications = Program "fixtures/switch/visible-type-applications" ["Main.hs"] ["-3", "9", "31", "True", "[9]", "2", "6", "6"]

typedDivision :: Variant
typedDivision = Swap "integral-division" "div-to-mod" "div" "mod"

visibleSites :: [Site]
visibleSites =
    [ site "quotient" typedDivision 16 12 0 "2"
    , site "total" foldSum 19 10 1 "24"
    , site "marked" foldSum 22 10 2 "43"
    , site "inclusive" (Swap "comparison-boundary" "greater-equal-to-greater" "(P.>=)" "(P.>)") 25 17 3 "False"
    , site "inclusive" (Swap "comparison-negation" "greater-equal-to-less" "(P.>=)" "(P.<)") 25 17 3 "False"
    , site "main" (Swap "list-slice" "take-to-drop" "P.take" "P.drop") 36 12 4 "[10]"
    , site "fromTerm" PlusToMinus 45 22 6 "4"
    , site "fromConstrainedTerm" MinusToPlus 51 38 7 "8"
    ]
  where
    foldSum = Swap "fold-monoid" "sum-to-product" "P.sum" "P.product"
    site name variant line column index changed = Site (Text.unpack name) variant (operatorAt "Main.hs" variant line column) (name :| []) [(index, changed)]

shadowedTypedDivision :: Occurrence
shadowedTypedDivision = operatorAt "Main.hs" typedDivision 28 25

typeAndTermBinders :: Program
typeAndTermBinders = Program "fixtures/switch/type-and-term-binders" ["Main.hs", "PlainTypes.hs"] ["2", "[7]", "2", "2", "2", "2"]

typeBinderSites :: [Site]
typeBinderSites =
    [ site "quotient" "PlainTypes.hs" typedDivision 6 12 0 "1"
    , site "prefix" "PlainTypes.hs" (Swap "list-slice" "take-to-drop" "take" "drop") 9 10 1 "[3]"
    , site "explicit" "Main.hs" typedDivision 11 27 4 "1"
    , site "invisible" "Main.hs" typedDivision 14 22 5 "1"
    ]
  where
    site name file variant line column index changed = Site (Text.unpack name) variant (operatorAt file variant line column) (name :| []) [(index, changed)]

termBinderOccurrences :: [Occurrence]
termBinderOccurrences = [operatorAt "Main.hs" typedDivision 8 20, operatorAt "PlainTypes.hs" typedDivision 12 21]

higherRankExpressions :: Program
higherRankExpressions = Program "fixtures/switch/higher-rank-expressions" ["Main.hs"] ["(True,True,False)", "(False,True)", "13", "5", "2", "2"]

higherRankSites :: [Site]
higherRankSites =
    [ site "ordered" (Swap "comparison-boundary" "greater-equal-to-greater" ">=" ">") 17 32 [(0, "(False,True,False)")]
    , site "below" (Swap "comparison-boundary" "less-to-less-equal" "<" "<=") 26 51 [(1, "(True,True)")]
    , site "ordered" greaterEqualToLess 17 32 [(0, "(False,False,True)")]
    , site "below" lessToGreaterEqual 26 51 [(1, "(True,False)")]
    , site "localState" PlusToMinus 31 31 [(2, "7")]
    , site "localState" MinusToPlus 33 20 []
    , site "continued" MinusToPlus 41 49 [(3, "9")]
    , site "qualified" (Swap "integral-division" "div-to-mod" "Prelude.div" "Prelude.mod") 47 21 [(5, "1")]
    ]
  where
    site name variant line column = Site (Text.unpack name) variant (operatorAt "Main.hs" variant line column) (name :| [])

shadowedLambdaDivision :: Occurrence
shadowedLambdaDivision = operatorAt "Main.hs" typedDivision 44 20

conditions :: Program
conditions = Program "fixtures/switch/conditions" ["Guarded.hs", "Hidden.hs", "Main.hs", "Qualified.hs"] ["'a'", "'b'", "'a'", "'a'", "False", "'a'", "True"]

conditionSites :: [Site]
conditionSites =
    [ negated "Guarded.hs" "choose" 7 7 "p" [(2, "'b'")]
    , condition "Main.hs" "choose" 8 19 "p" "not (p)" [(0, "'b'")]
    , condition "Qualified.hs" "choose" 7 23 "p" "P.not (p)" [(1, "'a'")]
    , condition "Qualified.hs" "prefix" 10 19 "p" "(P.not (p))" []
    , condition "Qualified.hs" "prefix" 10 21 "q" "(P.not (q))" [(4, "True")]
    , Site "prefix connective" prefixAnd (operatorAt "Qualified.hs" prefixAnd 10 14) ("prefix" :| []) [(4, "True")]
    , Site "layout" (Swap "condition-negation" "" predicate ("not (\n       " <> predicate <> "\n             )")) (Occurrence "Main.hs" 22 8 15 predicate) ("layout" :| []) [(3, "'b'")]
    ]
  where
    prefixAnd :: Variant
    prefixAnd = Swap "boolean-connective" "and-to-or" "(&&)" "(||)"
    predicate :: Text
    predicate = "let flag = p\n           test = flag\n       in test"

formGuardRefusal, methodGuardRefusal :: IO RejectedCandidate
formGuardRefusal = guardRefusal "Forms.hs" 30 7 "otherwise"
methodGuardRefusal = guardRefusal "MethodDispatch.hs" 24 11 "otherwise"

uncoveredGuardRefusals :: [IO RejectedCandidate]
uncoveredGuardRefusals = [guardRefusal "Uncovered.hs" line column "otherwise" | (line, column) <- [(25, 7), (30, 7), (37, 11)]]

guardRefusal :: FilePath -> Int -> Int -> Text -> IO RejectedCandidate
guardRefusal file line column originalGuard =
    patternCoverageRejection file line column (Swap "condition-negation" "" originalGuard ("not (" <> originalGuard <> ")"))

condition :: FilePath -> Text -> Int -> Int -> Text -> Text -> [(Int, String)] -> Site
condition file binding line column from to =
    let variant = Swap "condition-negation" "" from to
     in Site (Text.unpack binding) variant (operatorAt file variant line column) (binding :| [])

negated :: FilePath -> Text -> Int -> Int -> Text -> [(Int, String)] -> Site
negated file binding line column from = condition file binding line column from ("not (" <> from <> ")")

operationSites :: [Site]
operationSites =
    [ negated "Operations.hs" "mixed" 15 15 "a" []
    , negated "Operations.hs" "mixed" 15 15 "a && b" []
    , negated "Operations.hs" "mixed" 15 20 "b" []
    , negated "Operations.hs" "mixed" 15 25 "c" [(11, "False")]
    , negated "Operations.hs" "both" 7 19 "left" [(4, "exception")]
    , negated "Operations.hs" "both" 7 27 "right" []
    , negated "Operations.hs" "eitherOne" 8 24 "left" [(5, "exception")]
    , negated "Operations.hs" "eitherOne" 8 32 "right" []
    , site "inclusive" 3 32 (Swap "comparison-boundary" "greater-equal-to-greater" ">=" ">") "False"
    , site "lower" 4 15 (Swap "comparison-boundary" "less-to-less-equal" "<" "<=") "True"
    , site "upper" 5 15 (Swap "comparison-boundary" "less-equal-to-less" "<=" "<") "False"
    , site "strict" 6 16 (Swap "comparison-boundary" "greater-to-greater-equal" ">" ">=") "True"
    , site "inclusive" 3 32 greaterEqualToLess "False"
    , site "lower" 4 15 lessToGreaterEqual "True"
    , site "upper" 5 15 lessEqualToGreater "False"
    , site "strict" 6 16 greaterToLessEqual "True"
    , site "both" 7 24 (Swap "boolean-connective" "and-to-or" "&&" "||") "exception"
    , site "eitherOne" 8 29 (Swap "boolean-connective" "or-to-and" "||" "&&") "exception"
    , site "every" 9 22 (Swap "fold-monoid" "all-to-any" "all" "any") "exception"
    , site "some" 10 21 (Swap "fold-monoid" "any-to-all" "any" "all") "exception"
    , site "prefix" 11 19 (Swap "list-slice" "take-to-drop" "take" "drop") "exception"
    , site "suffix" 12 19 (Swap "list-slice" "drop-to-take" "drop" "take") "True"
    , foldSite "conjunction" 17 18 (Swap "fold-monoid" "and-to-or" "and" "or") [(12, "exception"), (14, "False")]
    , foldSite "disjunction" 18 18 (Swap "fold-monoid" "or-to-and" "or" "and") [(13, "exception"), (15, "True")]
    , foldSite "total" 21 9 (Swap "fold-monoid" "sum-to-product" "sum" "product") [(16, "1"), (18, "24")]
    , foldSite "multiply" 23 12 (Swap "fold-monoid" "product-to-sum" "product" "sum") [(17, "0"), (19, "9")]
    , foldSite "matches" 25 17 equalToNotEqual [(20, "False"), (22, "exception")]
    , foldSite "differs" 26 17 notEqualToEqual [(21, "True"), (23, "True")]
    , booleanSite "Main.hs" ("instance Eq Probe" :| ["=="]) 10 14 trueToFalse [(22, "False")]
    , booleanSite "Main.hs" ("instance Eq Probe" :| ["/="]) 11 28 falseToTrue []
    , mainBoolean 24 19 falseToTrue [(4, "exception")]
    , mainBoolean 25 24 trueToFalse [(5, "exception")]
    , mainBoolean 26 24 falseToTrue [(6, "exception")]
    , mainBoolean 27 23 trueToFalse [(7, "exception")]
    , mainBoolean 30 30 trueToFalse [(10, "False")]
    , mainBoolean 31 20 falseToTrue []
    , mainBoolean 31 26 trueToFalse []
    , mainBoolean 31 31 trueToFalse [(11, "False")]
    , mainBoolean 32 27 falseToTrue [(12, "exception")]
    , mainBoolean 33 27 trueToFalse [(13, "exception")]
    , booleanSite "Operations.hs" ("shadow" :| []) 13 23 falseToTrue []
    , booleanSite "Operations.hs" ("shadow" :| []) 13 30 trueToFalse []
    ]
  where
    site binding line column variant changed =
        foldSite binding line column variant [(line - 3, changed)]
    foldSite binding line column variant = Site (Text.unpack binding) variant (operatorAt "Operations.hs" variant line column) (binding :| [])

operationRefusals :: [(FilePath, [IO RejectedCandidate])]
operationRefusals =
    [("Operations.hs", [rejection "and-to-or" "&&" "||" 17, rejection "or-to-and" "||" "&&" 22])]
  where
    rejection name from to column =
        let variant = Swap "boolean-connective" name from to
         in rejectedCandidate variant (operatorAt "Operations.hs" variant 15 column) from (Just to) ReplacementReadsDifferently "fixity"

{- | Every switch program, each with every module mutable.
The manifest of a module without any of these sites or rejected candidates lists no mutant and no rejected candidate.
-}
sweptPrograms :: [SweptProgram]
sweptPrograms =
    [ everyModule conditions conditionSites [("Guarded.hs", [guardRefusal "Guarded.hs" 8 7 "otherwise"]), ("Hidden.hs", [rejectedCandidate hidden (operatorAt "Hidden.hs" hidden 6 19) "p" (Just "not (p)") ReplacementNotInScope ""])]
    , everyModule operations operationSites operationRefusals
    , everyModule integralDivision divisionSites [("Main.hs", [rejectedCandidate infixDivision shadowedDivision "`div`" (Just "`mod`") ReplacementShadowed ""])]
    , everyModule visibleApplications visibleSites [("Main.hs", [rejectedCandidate typedDivision shadowedTypedDivision "div" (Just "mod") ReplacementShadowed ""])]
    , everyModule typeAndTermBinders typeBinderSites [(occurrenceFile at, [rejectedCandidate typedDivision at "div" (Just "mod") ReplacementShadowed ""]) | at <- termBinderOccurrences]
    , everyModule higherRankExpressions higherRankSites [("Main.hs", [rejectedCandidate typedDivision shadowedLambdaDivision "div" (Just "mod") ReplacementShadowed ""])]
    , everyModule enumerations enumerationSites []
    , everyModule comprehensions comprehensionSites []
    , everyModule recordFields recordFieldSites []
    , everyModule recordPuns [explicitFieldSum] []
    , everyModule booleanConstants booleanConstantSites []
    , everyModule booleanPatternCoverage [conditionalFlag, negated "Main.hs" "main" 16 47 "False" [(0, "\"gcpa\"")]] booleanCoverageRefusals
    , everyModule booleanScope booleanScopeSites booleanScopeRefusals
    , everyModule predicateSlices predicateSliceSites predicateSliceRefusals
    , everyModule extrema extremumSites extremumRefusals
    , everyModule extendedComprehensions extendedComprehensionSites []
    , everyModule forms (formSites <> formBoundaries <> [monomorphicSite, lexicalSectionSite] <> signatureSites) [("Forms.hs", [formGuardRefusal])]
    , everyModule activation activationSites []
    , everyModule rejections rejectionSites rejectedCandidates
    , everyModule notCandidates (nonCandidateSites <> [outsideSite]) []
    , everyModule booleanFixity fixitySites fixityRefusals
    , everyModule multiWayIf multiWaySites [("Main.hs", [guardRefusal "Main.hs" 11 11 "otherwise"])]
    , everyModule uncovered (uncoveredModuleSites <> methodSites <> tupleSites <> reversedListSites) [("Uncovered.hs", uncoveredGuardRefusals), ("MethodDispatch.hs", [methodGuardRefusal])]
    , SweptProgram unrepresentable Nothing Nothing
    , everyModule traced [tracedTaken, tracedBranch, tracedCondition, tracedBoundary, tracedOpposite, untakenBranchSite, neverCalledSite, tracedRepeated, tracedSum] [("Main.hs", [guardRefusal "Main.hs" 32 21 "not (null path)"])]
    , everyModule laziness lazySites []
    , everyModule absorbed [absorbedSite] []
    , everyModule collision [earlySite, afterSite] displacedCandidates
    , everyModule literate literateSites [("LiterateCpp.lhs", [rejectedCandidate foldVariant literateFold "sum" (Just "product") SpanTextMismatch "preprocessed replacement"])]
    , everyModule preprocessed ([keptSite, cppSite] <> cppOperandSites) preprocessedCandidates
    , everyModule positions positionSites []
    , everyModule scope scopeSites (outOfScopeCandidates <> orderCandidates <> [(occurrenceFile hiddenPlusMinus, [rejectedCandidate MinusToPlus hiddenPlusMinus "-" (Just "+") ReplacementNotInScope ""])])
    , everyModule shadowing shadowingSites shadowedCandidates
    , everyModule negation negationSites negationCandidates
    , everyModule validation validationSites []
    , (everyModule validation [differenceSite] (validatedCandidates PlusToNegate TypeMismatch)){sweptCatalog = Just ("plus-to-negate", negateCatalog)}
    , (everyModule validation [differenceSite] (validatedCandidates PlusToDivide CoreLint)){sweptCatalog = Just ("plus-to-divide", divideCatalog)}
    , (everyModule validation timesSites (validatedCandidates (Swap "renamed-operator" "plus-to-negate" "+" "negate") TypeMismatch)){sweptCatalog = Just ("renamed-operator", timesCatalog)}
    ]
  where
    hidden :: Variant
    hidden = Swap "condition-negation" "" "p" "not (p)"
    everyModule :: Program -> [Site] -> [(FilePath, [IO RejectedCandidate])] -> SweptProgram
    everyModule program sites rejected =
        SweptProgram program Nothing . Just $
            [ ExpectedModule file [site | site <- sites, occurrenceFile (siteOccurrence site) == file] (fromMaybe [] (lookup file rejected))
            | file <- programModules program
            ]

-- | Every occurrence that a test names, with the program whose sources hold it.
namedOccurrences :: [(Program, [Occurrence])]
namedOccurrences =
    [ (forms, map siteOccurrence (formSites <> formBoundaries <> [monomorphicSite, lexicalSectionSite] <> signatureSites))
    , (integralDivision, shadowedDivision : map siteOccurrence divisionSites)
    , (visibleApplications, shadowedTypedDivision : map siteOccurrence visibleSites)
    , (typeAndTermBinders, termBinderOccurrences <> map siteOccurrence typeBinderSites)
    , (higherRankExpressions, shadowedLambdaDivision : map siteOccurrence higherRankSites)
    , (enumerations, map siteOccurrence enumerationSites)
    , (comprehensions, map siteOccurrence comprehensionSites)
    , (recordFields, map siteOccurrence recordFieldSites)
    , (recordPuns, [siteOccurrence explicitFieldSum])
    , (booleanConstants, map siteOccurrence booleanConstantSites)
    , (booleanPatternCoverage, [siteOccurrence conditionalFlag])
    , (booleanScope, map siteOccurrence booleanScopeSites)
    , (predicateSlices, map siteOccurrence predicateSliceSites)
    , (extrema, map siteOccurrence extremumSites)
    , (extendedComprehensions, map siteOccurrence extendedComprehensionSites)
    , (activation, map siteOccurrence activationSites)
    , (rejections, map siteOccurrence rejectionSites <> [rightSectionPlus, shiftedPlus])
    , (notCandidates, map siteOccurrence nonCandidateSites <> [ownPlus, outsidePlus])
    , (booleanFixity, map siteOccurrence fixitySites)
    , (multiWayIf, map siteOccurrence multiWaySites)
    , (uncovered, map siteOccurrence (uncoveredModuleSites <> methodSites <> tupleSites <> reversedListSites) <> map snd uncoveredPluses)
    , (unrepresentable, zeroLineNeighbours)
    , (traced, map siteOccurrence [tracedTaken, tracedBranch, tracedCondition, tracedBoundary, tracedOpposite, tracedRepeated, tracedSum] <> [untakenBranchPlus, neverCalledMinus])
    , (laziness, map siteOccurrence lazySites)
    , (literate, literateFold : map siteOccurrence literateSites)
    , (absorbed, [siteOccurrence absorbedSite])
    , (collision, map siteOccurrence [earlySite, afterSite] <> [movedPlus])
    , (preprocessed, map siteOccurrence ([keptSite, cppSite] <> cppOperandSites) <> preprocessedPluses)
    , (positions, map siteOccurrence positionSites)
    , (scope, map siteOccurrence scopeSites <> map fst outOfScopePluses <> [occurrence | (occurrence, _, _) <- orderPluses] <> [hiddenPlusMinus])
    , (shadowing, map siteOccurrence shadowingSites <> shadowedPluses <> [nestedPlus, plusArgumentMinus, mutualPlus])
    , (negation, map siteOccurrence negationSites <> map fst negationPluses <> [displacedSectionPlus])
    , (validation, map siteOccurrence validationSites)
    ]

-- | The lines that the program prints when the site's mutant is active.
activeLines :: Program -> Site -> [String]
activeLines program site = [fromMaybe line (lookup index (siteChanges site)) | (index, line) <- zip [0 ..] (programBaseline program)]

-- | The mutant that the manifest lists for the site.
mutantRecord :: Site -> IO MutantRecord
mutantRecord site = do
    operator <- operatorOf (siteVariant site)
    span' <- occurrenceSpan (siteOccurrence site)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = variantName (siteVariant site)
            , mutantSpan = span'
            , mutantOriginal = original (siteVariant site)
            , mutantReplacement = replacement (siteVariant site)
            , mutantDeclarationPath = siteDeclarationPath site
            , mutantOccurrences = 1
            , mutantBoundaryOperand =
                let at = siteOccurrence site
                 in lookup
                        (occurrenceFile at, occurrenceLine at, occurrenceStartColumn at)
                        [ (("Forms.hs", 29, 13), "(10 :: Int)")
                        , (("Forms.hs", 49, 24), "(5 :: Int)")
                        , (("Forms.hs", 55, 22), "(0 :: Int)")
                        , (("Traced.hs", 7, 19), "(0 :: Int)")
                        , (("Transformed.hs", 8, 31), "(0 :: Int)")
                        , (("Uncovered.hs", 29, 24), "(0 :: Int)")
                        , (("Uncovered.hs", 36, 17), "(6 :: Int)")
                        ]
            }

-- | A candidate of @arithmetic-operator@ that the manifest lists as rejected at the occurrence, with this original text, replacement, reason, and detail.
rejectedCandidate :: Variant -> Occurrence -> Text -> Maybe Text -> RejectionReason -> Text -> IO RejectedCandidate
rejectedCandidate variant occurrence originalText replacementText reason detail = do
    operator <- operatorOf variant
    span' <- occurrenceSpan occurrence
    pure
        RejectedCandidate
            { candidateOperator = operator
            , candidateVariant = variantName variant
            , candidateSpan = span'
            , candidateOriginal = originalText
            , candidateReplacement = replacementText
            , candidateReason = reason
            , candidateDetail = detail
            }

occurrenceSpan :: Occurrence -> IO SourceSpan
occurrenceSpan occurrence =
    either
        (\rejection -> assertFailure ("the test expects a rejected span: " <> show rejection))
        pure
        (sourceSpan (occurrenceLine occurrence) (occurrenceStartColumn occurrence) (occurrenceLine occurrence + Text.count "\n" (occurrenceText occurrence)) (occurrenceEndColumn occurrence))

{- | The id that the mutant of this variant at the one-character operator has, derived the way that the manifest's encoder derives it.
A test gives it to @INFECTOR_ACTIVE@, also for an occurrence that the plugin mustn't switch.
-}
mutantIdFor :: Variant -> Occurrence -> IO String
mutantIdFor variant occurrence = do
    operator <- operatorOf variant
    path <- either (\rejection -> assertFailure ("the test expects a rejected source path: " <> show rejection)) pure (parseSourcePath (Text.pack (occurrenceFile occurrence)))
    span' <- occurrenceSpan occurrence
    pure . Text.unpack . renderMutantId . mutantIdOf $
        MutantKey
            { keyPath = path
            , keySpan = span'
            , keyOperator = operator
            , keyVariant = variantName variant
            , keyOriginal = original variant
            , keyReplacement = replacement variant
            }

-- | The operator of the catalog that holds the variant, @renamed-operator@ for the variants of 'timesCatalog' and @arithmetic-operator@ for the others.
operatorOf :: Variant -> IO OperatorId
operatorOf variant = either (\rejection -> assertFailure ("the test expects a rejected operator id: " <> show rejection)) pure (parseOperatorId name)
  where
    name :: Text
    name = case variant of
        Swap family _ _ _ -> family
        GreaterToGreaterEqual -> "comparison-boundary"
        PlusToTimes -> "renamed-operator"
        RenamedMinusToPlus -> "renamed-operator"
        _ -> "arithmetic-operator"

variantName :: Variant -> Text
variantName variant = case variant of
    Swap _ name _ _ -> name
    PlusToMinus -> "plus-to-minus"
    MinusToPlus -> "minus-to-plus"
    GreaterToGreaterEqual -> "greater-to-greater-equal"
    PlusToNegate -> "plus-to-negate"
    PlusToDivide -> "plus-to-divide"
    PlusToTimes -> "plus-to-times"
    RenamedMinusToPlus -> "minus-to-plus"

original :: Variant -> Text
original variant = case variant of
    Swap _ _ from _ -> from
    PlusToMinus -> "+"
    MinusToPlus -> "-"
    GreaterToGreaterEqual -> ">"
    PlusToNegate -> "+"
    PlusToDivide -> "+"
    PlusToTimes -> "+"
    RenamedMinusToPlus -> "-"

replacement :: Variant -> Text
replacement variant = case variant of
    Swap _ _ _ to -> to
    PlusToMinus -> "-"
    MinusToPlus -> "+"
    GreaterToGreaterEqual -> ">="
    PlusToNegate -> "negate"
    PlusToDivide -> "/"
    PlusToTimes -> "*"
    RenamedMinusToPlus -> "+"
