{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Whether the plugin switches a candidate of a catalog's operator or rejects it, decided from values that the plugin gathered beforehand.
A candidate is a use of a variant's original method with a real source span.
-}
module Infector.Ghc.CandidateDecision (
    Variant (..),
    CandidateFacts (..),
    ScopedEntity (..),
    CandidateDecision (..),
    decideCandidate,
    rejectedSwitch,
    instrumentation,
) where

import Data.Kind (Type)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Parser.Lexer (ParserOpts)
import GHC.Unit.Module (ModuleName)
import Infector.Ghc.Preprocessed (SourceBuffer, positionFailure, tokenContext)
import Infector.Ghc.WrittenName (readsAsInfixMinus, replaceWrittenName)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation, instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions),
    MutantRecord (MutantRecord, mutantBoundaryOperand, mutantDeclarationPath, mutantOccurrences, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan, mutantVariant),
    RejectedCandidate (RejectedCandidate, candidateDetail, candidateOperator, candidateOriginal, candidateReason, candidateReplacement, candidateSpan, candidateVariant),
    RejectionReason (OtherFile, ReplacementNotInScope, ReplacementReadsDifferently, ReplacementShadowed, SpanTextMismatch),
 )
import Infector.Protocol.MutantIdentity (
    MutantKey (MutantKey, keyOperator, keyOriginal, keyPath, keyReplacement, keySpan, keyVariant),
    OperatorId,
    SourcePath,
    SourceSpan,
    SpanRejection,
    mutantIdOf,
    sourceSpan,
 )
import Infector.Protocol.SourceText (SourceText, spanText)

-- | A variant of the catalog's operator, by its name and the texts of its original and its replacement in the source.
type Variant :: Type
data Variant = Variant
    { variantName :: Text
    -- ^ The variant's name, such as @plus-to-minus@.
    , originalText :: Text
    -- ^ The text of the original method, such as @+@.
    , replacementText :: Text
    -- ^ The text of the replacement method, such as @-@.
    }
    deriving stock (Eq, Show)

-- | What the plugin knows about a candidate before it decides about it.
type CandidateFacts :: Type
data CandidateFacts = CandidateFacts
    { candidateFactVariant :: Variant
    , candidateStartLine :: Int
    , candidateStartColumn :: Int
    , candidateEndLine :: Int
    , candidateEndColumn :: Int
    -- ^ One past the last character.
    , candidateFile :: Text
    -- ^ The name of the file that the span names, as the span holds it.
    , candidateInOwnFile :: Bool
    -- ^ Whether the real path of that file is the module's canonical source path.
    , candidateBooleanFixityConflict :: Bool
    , candidateRightSectionOperator :: Bool
    -- ^ Whether the candidate is the operator of a right section.
    , candidateLexedSource :: SourceBuffer
    , candidateBufferSpan :: Maybe (Int, Int)
    -- ^ The start and the end of the occurrence's span in that buffer, in code points, or nothing when the span has none.
    , candidateLexicalNegation :: Bool
    -- ^ Whether the module enables @LexicalNegation@.
    , candidateParserOptions :: ParserOpts
    , candidateReplacementEntities :: Maybe ModuleName -> [ScopedEntity]
    -- ^ The entities visible through the qualifier written at the occurrence.
    , candidateReplacementBound :: Bool
    -- ^ Whether the enclosing top-level declaration binds a name with the replacement's spelling anywhere inside it.
    , candidateBoundaryOperand :: Maybe Text
    , candidateDeclarations :: NonEmpty Text
    -- ^ The names of the declarations that enclose the candidate, outermost first.
    }

-- | An entity that a spelling names in a module's top-level scope.
type ScopedEntity :: Type
data ScopedEntity = ScopedEntity
    { entityIsReplacement :: Bool
    -- ^ Whether the entity is the replacement method that the candidate's mutant calls.
    , entityModule :: Text
    -- ^ The name of the module that defines the entity.
    }
    deriving stock (Show)

-- | What the plugin does with a candidate.
type CandidateDecision :: Type
data CandidateDecision
    = -- | It switches the candidate as the mutant with this key, whose declaration path this is.
      Switch MutantKey (NonEmpty Text) (Maybe Text)
    | -- | It rejects the candidate.
      Reject RejectedCandidate
    deriving stock (Show)

{- | The decision about a candidate of the operator in the module whose source file has this source path and this text.
Six checks run in a fixed order, and the first one that fails decides.

First, a span that names another file gives @other-file@ with the file's name as the detail.
Then a span whose variable token differs from the catalog name gives @span-text-mismatch@ with the text at the span.
A span that covers no text gives the same, and the detail of both is empty.

The compiler buffer must place the candidate at the reported token.
With CPP, line markers associate the physical buffer position with the source file and line.
A changed source line or an unavailable mapping gives @preprocessed@, and a displaced occurrence in plain source gives @displaced@.

Then the replacement's text must read as an operator at the occurrence.
A candidate that fails gives @replacement-reads-differently@ with the operator as the original text and the replacement's text as the replacement.
Without @LexicalNegation@, the plus sign of a right section fails with the detail @section@, because the patched section would be a negative number.
Under @LexicalNegation@, the patched section is a right section of the minus sign, so the negation rule alone judges a right section there.
The negation rule applies to a candidate whose replacement's text is @-@, and it fails such a candidate with the detail @negation@.
The module's lexer must return an infix minus at the mapped position in the edited input.
A prefix minus or a signed literal fails.

Then the replacement's spelling, with its written qualifier, must resolve in the module's top-level scope to exactly one entity, the variant's replacement method.
The entities that count are all that a use of the spelling as a variable in an expression can name in the module.
A record field's selector counts where the module has it as a function, also when the module imports the field.
A candidate that fails gives @replacement-not-in-scope@ with the operator as the original text and the replacement's text as the replacement.
Its detail is empty when no entity has the spelling.
Otherwise it names the modules that define the entities found, in ascending order and joined by a comma and a space.
The order compares the names as text, and a module that defines two of the entities appears twice.

Last, an unqualified replacement must have no local binding of its spelling inside the enclosing top-level declaration.
A top-level declaration is one element of the module's typechecked bindings.
Declarations that call each other without type signatures thus form one declaration, and their bindings count together.
The rule over-rejects there on purpose, since a binding of one member rejects a candidate of the other.
The rule is conservative on purpose, so a binding counts also where its scope doesn't cover the candidate.
The plugin counts the spelling of every local variable inside the declaration, and a use of an entity that the module defines binds nothing.
Where such an entity has the replacement's spelling as a variable, the scope check rejects already.
Every binding counts, also one in a form that the traversal doesn't enter, such as a statement of a @do@ block, or one that a record wildcard makes.
A candidate that fails gives @replacement-shadowed@ with the same original text and replacement and an empty detail.
Every other candidate goes on to the validation that @mkPlugin@ describes, and it switches when that passes.
No decision looks at another candidate, so a candidate in its place switches also when a displaced candidate reports the same span.
Left with the reason when the candidate's lines and columns make no source span.
-}
decideCandidate :: OperatorId -> SourcePath -> SourceText -> CandidateFacts -> Either SpanRejection CandidateDecision
decideCandidate operator path text facts =
    decided <$> sourceSpan (candidateStartLine facts) (candidateStartColumn facts) (candidateEndLine facts) (candidateEndColumn facts)
  where
    variant :: Variant
    variant = candidateFactVariant facts

    decided :: SourceSpan -> CandidateDecision
    decided site
        | not (candidateInOwnFile facts) = rejected site "" Nothing OtherFile (candidateFile facts)
        | Just original <- found
        , Just (qualifier, replacement) <- replaceWrittenName (candidateParserOptions facts) (originalText variant) (replacementText variant) original =
            check site original qualifier replacement
        | otherwise = rejected site (fromMaybe "" found) Nothing SpanTextMismatch ""
      where
        found = spanText text site

    check :: SourceSpan -> Text -> Maybe ModuleName -> Text -> CandidateDecision
    check site original qualifier replacement
        | Just detail <- positionFailure (candidateLexedSource facts) text (candidateFile facts) site (candidateBufferSpan facts) original = rejected site original Nothing SpanTextMismatch detail
        | candidateBooleanFixityConflict facts && originalText variant `elem` ["&&", "||"] = refuse ReplacementReadsDifferently "fixity"
        | candidateRightSectionOperator facts && replacement == "-" && not (candidateLexicalNegation facts) = refuse ReplacementReadsDifferently "section"
        | replacement == "-" && not (maybe False (readsAsInfixMinus (candidateParserOptions facts)) surroundings) = refuse ReplacementReadsDifferently "negation"
        | not resolvesToReplacement = refuse ReplacementNotInScope (Text.intercalate ", " (sort (map entityModule entities)))
        | Nothing <- qualifier, candidateReplacementBound facts = refuse ReplacementShadowed ""
        | otherwise =
            Switch
                MutantKey
                    { keyPath = path
                    , keySpan = site
                    , keyOperator = operator
                    , keyVariant = variantName variant
                    , keyOriginal = original
                    , keyReplacement = replacement
                    }
                (candidateDeclarations facts)
                (candidateBoundaryOperand facts)
      where
        refuse :: RejectionReason -> Text -> CandidateDecision
        refuse = rejected site original (Just replacement)

        surroundings = tokenContext (candidateLexedSource facts) text (candidateFile facts) site original

        entities :: [ScopedEntity]
        entities = candidateReplacementEntities facts qualifier

        -- Whether the replacement's spelling names exactly one entity, the method of the mutant.
        resolvesToReplacement :: Bool
        resolvesToReplacement = case entities of
            [entity] -> entityIsReplacement entity
            _ -> False

    rejected :: SourceSpan -> Text -> Maybe Text -> RejectionReason -> Text -> CandidateDecision
    rejected site original replacement reason detail =
        Reject
            RejectedCandidate
                { candidateOperator = operator
                , candidateVariant = variantName variant
                , candidateSpan = site
                , candidateOriginal = original
                , candidateReplacement = replacement
                , candidateReason = reason
                , candidateDetail = detail
                }

{- | The rejection of a candidate that the decision switched, for a reason that a later check found.
It holds the key's original text and replacement and an empty detail.
-}
rejectedSwitch :: RejectionReason -> MutantKey -> CandidateDecision
rejectedSwitch reason key =
    Reject
        RejectedCandidate
            { candidateOperator = keyOperator key
            , candidateVariant = keyVariant key
            , candidateSpan = keySpan key
            , candidateOriginal = keyOriginal key
            , candidateReplacement = Just (keyReplacement key)
            , candidateReason = reason
            , candidateDetail = ""
            }

{- | The collections of an instrumented module whose candidates the plugin decided this way.
Switches that share a mutant's id make one mutant that counts them, with the declaration path of the first of them.
-}
instrumentation :: [CandidateDecision] -> Instrumentation
instrumentation decisions =
    Instrumentation
        { instrumentationMutants = Map.elems (Map.fromListWith counted [(mutantIdOf key, mutant key declarations operand) | Switch key declarations operand <- decisions])
        , instrumentationRejected = [candidate | Reject candidate <- decisions]
        , instrumentationSkippedRegions = []
        }
  where
    counted :: MutantRecord -> MutantRecord -> MutantRecord
    counted later earlier = earlier{mutantOccurrences = mutantOccurrences earlier + mutantOccurrences later}

    mutant :: MutantKey -> NonEmpty Text -> Maybe Text -> MutantRecord
    mutant key declarations operand =
        MutantRecord
            { mutantOperator = keyOperator key
            , mutantVariant = keyVariant key
            , mutantSpan = keySpan key
            , mutantOriginal = keyOriginal key
            , mutantReplacement = keyReplacement key
            , mutantDeclarationPath = declarations
            , mutantOccurrences = 1
            , mutantBoundaryOperand = operand
            }
