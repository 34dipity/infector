{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

{- | The manifest that the plugin writes for each module whose canonical source path is in the session's mutable set, and its JSON encoding.
The plugin writes no manifest for any other module.
Every JSON key is kebab-case, and the documentation of each type names its keys in the order the encoder writes them.
-}
module Infector.Protocol.Manifest (
    Manifest (..),
    PluginIdentity (..),
    SourceFile (..),
    ModuleOutcome (Instrumented, InternalError),
    withProofInputs,
    moduleProofInputs,
    IgnoreDirective (..),
    withIgnoreDirectives,
    moduleIgnoreDirectives,
    directiveMembers,
    Instrumentation (..),
    MutantRecord (..),
    mutantRecordId,
    MutantOrder,
    mutantOrder,
    mutantKeyMembers,
    RejectedCandidate (..),
    rejectedCandidateId,
    reportedCandidateJson,
    RejectionReason (..),
    renderRejectionReason,
    parseRejectionReason,
    SkippedRegion (..),
    SkipReason (..),
    renderSkipReason,
    parseSkipReason,
    encodeManifest,
) where

import Data.ByteString (ByteString)
import Data.Foldable (find, toList)
import Data.Kind (Type)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Protocol.BooleanProof (ProofInput (LocatedProof, PeerProof, ProofInput), pathEvidence)
import Infector.Protocol.Digest (Digest, renderDigest)
import Infector.Protocol.Json (Json (JsonArray, JsonNumber, JsonObject, JsonString), renderJson)
import Infector.Protocol.MutantIdentity (
    MutantId,
    MutantKey (MutantKey, keyOperator, keyOriginal, keyPath, keyReplacement, keySpan, keyVariant),
    OperatorId,
    SourcePath,
    SourceSpan,
    mutantIdOf,
    renderMutantId,
    renderOperatorId,
    renderSourcePath,
    spanEndColumn,
    spanEndLine,
    spanStartColumn,
    spanStartLine,
 )
import Infector.Protocol.OperatorCatalog (OperatorFamily, OperatorSwap (swapOriginal, swapReplacement, swapVariant), familyName, familySwaps)
import Infector.Protocol.Session (SessionDigest, renderSessionDigest)

{- | One mutable module's manifest, encoded as an object with the keys @schema@, @plugin@, @session@, @unit@, @module@, @source@, and @status@, followed by the keys of its outcome.
Format 4 adds guarded paths, multivariate arithmetic, and separate switch positions for two independent activations.
Format 5 records ignore directives and retains the proof inputs when present.
A span is an object with the keys @start-line@, @start-column@, @end-line@, and @end-column@.
-}
type Manifest :: Type
data Manifest = Manifest
    { manifestPlugin :: PluginIdentity
    , manifestSession :: SessionDigest
    -- ^ The digest of the session file that the plugin read.
    , manifestUnit :: Text
    -- ^ The id of the unit that compiled the module.
    , manifestModule :: Text
    -- ^ The module name.
    , manifestSource :: SourceFile
    , manifestOutcome :: ModuleOutcome
    }
    deriving stock (Eq, Show)

-- | The plugin that wrote the manifest, encoded with the keys @version@ and @build@.
type PluginIdentity :: Type
data PluginIdentity = PluginIdentity
    { pluginVersion :: Text
    -- ^ The version from the plugin's Cabal package description.
    , pluginBuild :: Digest
    -- ^ The digest that the plugin computes from its own sources while it compiles, written as 16 lowercase hexadecimal digits.
    }
    deriving stock (Eq, Show)

-- | The module's source file, encoded with the keys @path@ and @hash@.
type SourceFile :: Type
data SourceFile = SourceFile
    { sourceFilePath :: SourcePath
    , sourceFileHash :: Digest
    {- ^ The digest of the source file's exact bytes, written as 16 lowercase hexadecimal digits.
    It equals the first eight bytes of the MD5 digest that GHC keeps for the module's source.
    -}
    }
    deriving stock (Eq, Show)

-- | What the plugin did with a mutable module.
type ModuleOutcome :: Type
data ModuleOutcome
    = -- | The key @status@ holds @instrumented@, and the keys @mutants@, @rejected@, and @skipped-regions@ follow.
      Installed Instrumentation (Map MutantId [ProofInput]) [IgnoreDirective]
    | {- | The key @status@ holds @internal-error@, and the key @detail@ follows with the rendered exception.
      The module stayed unchanged, and no collection key appears.
      -}
      InternalError Text
    deriving stock (Eq, Show)

-- | Instrumentation shared by the manifest formats.
pattern Instrumented :: Instrumentation -> ModuleOutcome
pattern Instrumented result <- Installed result _ _
  where
    Instrumented result = Installed result Map.empty []

{-# COMPLETE Instrumented, InternalError #-}

-- | Attach the Boolean terms for each source edit to the bytes fingerprinted by GHC.
withProofInputs :: Instrumentation -> Map MutantId [ProofInput] -> ModuleOutcome
withProofInputs result inputs = Installed result inputs []

-- | Format 1 and failed modules carry no evidence.
moduleProofInputs :: ModuleOutcome -> Map MutantId [ProofInput]
moduleProofInputs (Installed _ proofs _) = proofs
moduleProofInputs (InternalError _) = Map.empty

{- | A whole-line comment, its reason for excluding edits, and the IDs of the edits it covers in the module.
An empty set records a directive that matched no edit.
-}
type IgnoreDirective :: Type
data IgnoreDirective = IgnoreDirective
    { directiveSpan :: SourceSpan
    , directiveReason :: Text
    , directiveMutants :: Set MutantId
    }
    deriving stock (Eq, Show)

-- | Record the module's directives alongside its instrumentation and proof inputs.
withIgnoreDirectives :: [IgnoreDirective] -> ModuleOutcome -> ModuleOutcome
withIgnoreDirectives directives (Installed result proofs _) = Installed result proofs directives
withIgnoreDirectives _ failure@InternalError{} = failure

-- | A failed module carries no directives.
moduleIgnoreDirectives :: ModuleOutcome -> [IgnoreDirective]
moduleIgnoreDirectives (Installed _ _ directives) = directives
moduleIgnoreDirectives (InternalError _) = []

-- | The collections of an instrumented module.
type Instrumentation :: Type
data Instrumentation = Instrumentation
    { instrumentationMutants :: [MutantRecord]
    , instrumentationRejected :: [RejectedCandidate]
    , instrumentationSkippedRegions :: [SkippedRegion]
    }
    deriving stock (Eq, Show)

{- | An accepted mutant, encoded with the keys @id@, @operator@, @variant@, @span@, @original@, @replacement@, @declaration-path@, and @occurrences@.
Its id derives from the manifest's source path and the mutant's span, operator, variant, original text, and replacement text.
-}
type MutantRecord :: Type
data MutantRecord = MutantRecord
    { mutantOperator :: OperatorId
    , mutantVariant :: Text
    , mutantSpan :: SourceSpan
    , mutantOriginal :: Text
    , mutantReplacement :: Text
    , mutantDeclarationPath :: NonEmpty Text
    {- ^ The names of the declarations from the top-level binding, which comes first, down to the innermost one that encloses the mutant.
    The encoder writes it as an array of strings.
    -}
    , mutantOccurrences :: Int
    -- ^ How many places of the typechecked syntax tree carry the mutant's span.
    , mutantBoundaryOperand :: Maybe Text
    -- ^ A closed Prelude literal at the comparison's type, when the source supplies one.
    }
    deriving stock (Eq, Show)

{- | A candidate that the plugin rejected, encoded with the keys @operator@, @variant@, @span@, @original@, @replacement@, @reason@, and @detail@.
The key @replacement@ appears only when the candidate has a replacement.
-}
type RejectedCandidate :: Type
data RejectedCandidate = RejectedCandidate
    { candidateOperator :: OperatorId
    , candidateVariant :: Text
    , candidateSpan :: SourceSpan
    , candidateOriginal :: Text
    , candidateReplacement :: Maybe Text
    , candidateReason :: RejectionReason
    , candidateDetail :: Text
    -- ^ The diagnostic or explanation behind the reason, which may be empty.
    }
    deriving stock (Eq, Show)

-- | Why the plugin rejected a candidate, encoded as the code in each constructor's documentation.
type RejectionReason :: Type
data RejectionReason
    = {- | @replacement-not-in-scope@.
      Its detail names the modules that define the entities that the replacement's spelling resolves to, in ascending order and joined by a comma and a space.
      It's empty when the spelling resolves to none.
      -}
      ReplacementNotInScope
    | {- | @replacement-shadowed@.
      The enclosing top-level declaration binds a name with the replacement's spelling, and the detail is empty.
      -}
      ReplacementShadowed
    | -- | @type-mismatch@, with an empty detail, when the Core types of the original occurrence and the replacement occurrence differ.
      TypeMismatch
    | -- | @core-lint@, with an empty detail, when Core Lint fails or throws on the original occurrence or the replacement occurrence.
      CoreLint
    | -- | @desugar-diagnostic@, with an empty detail, when the desugaring of either occurrence fails or throws.
      DesugarDiagnostic
    | -- | @inside-splice@
      InsideSplice
    | -- | @other-file@
      OtherFile
    | {- | @span-text-mismatch@.
      Its detail is empty when the text at the span isn't the operator.
      It's @preprocessed@ when the buffer that GHC lexed isn't the source text, and @displaced@ when the occurrence stands elsewhere in that text.
      -}
      SpanTextMismatch
    | -- | @literal-witness-unrecognized@
      LiteralWitnessUnrecognized
    | {- | @replacement-reads-differently@.
      The replacement's text at the occurrence would lex or parse as something other than the operator.
      Its detail is @section@ for the plus sign of a right section without @LexicalNegation@, whose patched text would be a negative number.
      It's @negation@ for a minus sign that could read as a prefix negation under @LexicalNegation@, or as a negative literal under @NegativeLiterals@.
      -}
      ReplacementReadsDifferently
    | -- | @no-binding-id@
      NoBindingId
    | -- | @partial-occurrence@
      PartialOccurrence
    | -- | @expansion-shape-unrecognized@
      ExpansionShapeUnrecognized
    | -- | GHC can use the constructor in a guard or case scrutinee to establish pattern coverage.
      PatternMatchCoverage
    | {- | @validation-exception@.
      A step of the candidate's validation raised an exception, such as a compiler panic or a preprocessor that doesn't start.
      Its detail names the step and gives the exception's text.
      -}
      ValidationException
    deriving stock (Bounded, Enum, Eq, Show)

-- | A region of the module that the plugin left uninstrumented, encoded with the keys @span@ and @reason@.
type SkippedRegion :: Type
data SkippedRegion = SkippedRegion
    { regionSpan :: SourceSpan
    , regionReason :: SkipReason
    }
    deriving stock (Eq, Show)

-- | Why the plugin skipped a region, encoded as the code in each constructor's documentation.
type SkipReason :: Type
data SkipReason
    = -- | @splice@: code that a splice or a quasi-quote produced.
      SpliceOutput
    | -- | @quote@: a Template Haskell quote.
      TemplateQuote
    | -- | @static@: a static form.
      StaticForm
    | -- | @arrow@: arrow notation.
      ArrowNotation
    | -- | @generated@: code that the compiler generated.
      GeneratedCode
    | -- | @applicative-do@: a @do@ block that GHC keeps unexpanded, as it does under @ApplicativeDo@.
      UnexpandedDo
    deriving stock (Bounded, Enum, Eq, Show)

{- | The manifest as UTF-8 JSON in the format that 'renderJson' describes.

The encoder orders the collections itself.
Mutants follow their start line, start column, operator, variant, end line, end column, original text, and replacement text.
Rejected candidates follow the same fields, then the reason code and the detail, with an absent replacement before any present one.
Skipped regions follow their start line, start column, end line, end column, and reason code.
Ignore directives follow their source spans, each with its mutant IDs in ascending order.
Texts and codes compare by code point, and members that tie on every field keep their input order.
-}
encodeManifest :: Manifest -> ByteString
encodeManifest manifest = renderJson (manifestJson manifest)

manifestJson :: Manifest -> Json
manifestJson manifest =
    JsonObject $
        [ ("schema", JsonNumber schema)
        , ("plugin", JsonObject [("version", JsonString (pluginVersion plugin)), ("build", JsonString (renderDigest (pluginBuild plugin)))])
        , ("session", JsonString (renderSessionDigest (manifestSession manifest)))
        , ("unit", JsonString (manifestUnit manifest))
        , ("module", JsonString (manifestModule manifest))
        , ("source", JsonObject [("path", JsonString (renderSourcePath (sourceFilePath source))), ("hash", JsonString (renderDigest (sourceFileHash source)))])
        ]
            <> outcomeJson (sourceFilePath source) (manifestOutcome manifest)
  where
    proofs = moduleProofInputs (manifestOutcome manifest)
    located LocatedProof{} = True
    located _ = False
    schema :: Int
    schema
        | not (null (moduleIgnoreDirectives (manifestOutcome manifest))) = 5
        | Map.null proofs = 1
        | any (any pathEvidence) proofs = 4
        | any (any located) proofs = 3
        | otherwise = 2

    plugin :: PluginIdentity
    plugin = manifestPlugin manifest

    source :: SourceFile
    source = manifestSource manifest

outcomeJson :: SourcePath -> ModuleOutcome -> [(Text, Json)]
outcomeJson path outcome = case outcome of
    Installed instrumentation proofs directives ->
        [ ("status", JsonString "instrumented")
        , ("mutants", JsonArray (map (mutantJson path) (sortOn mutantOrder (instrumentationMutants instrumentation))))
        , ("rejected", JsonArray (map candidateJson (sortOn candidateOrder (instrumentationRejected instrumentation))))
        , ("skipped-regions", JsonArray (map regionJson (sortOn regionOrder (instrumentationSkippedRegions instrumentation))))
        ]
            <> [("proofs", JsonArray [JsonObject [("id", JsonString (renderMutantId identifier)), ("inputs", JsonArray (map input terms))] | (identifier, terms) <- Map.toAscList proofs]) | not (Map.null proofs)]
            <> [("ignore-directives", JsonArray (map directive (sortOn directiveSpan directives))) | not (null directives)]
    InternalError detail -> [("status", JsonString "internal-error"), ("detail", JsonString detail)]
  where
    directive entry =
        JsonObject $
            directiveMembers entry
                <> [("mutants", JsonArray (map (JsonString . renderMutantId) (Set.toAscList (directiveMutants entry))))]

    input (ProofInput count before after) = JsonObject [("occurrences", JsonNumber count), ("original", JsonString before), ("replacement", JsonString after)]
    input (LocatedProof sites before after) = JsonObject [("positions", JsonArray (map JsonNumber sites)), ("original", JsonString before), ("replacement", JsonString after)]
    input (PeerProof peer left right here there) = JsonObject [("peer", JsonString (renderMutantId peer)), ("positions", JsonArray (map JsonNumber left)), ("peer-positions", JsonArray (map JsonNumber right)), ("replacement", JsonString here), ("peer-replacement", JsonString there)]

-- | The location and reason that a manifest and a report share for a directive.
directiveMembers :: IgnoreDirective -> [(Text, Json)]
directiveMembers entry = [("span", spanJson (directiveSpan entry)), ("reason", JsonString (directiveReason entry))]

mutantJson :: SourcePath -> MutantRecord -> Json
mutantJson path mutant =
    JsonObject $
        mutantKeyMembers path mutant
            <> [ ("declaration-path", JsonArray (map JsonString (toList (mutantDeclarationPath mutant))))
               , ("occurrences", JsonNumber (mutantOccurrences mutant))
               ]
            <> foldMap (\operand -> [("boundary-operand", JsonString operand)]) (mutantBoundaryOperand mutant)

{- | The members of a mutant's id and key fields, which the manifest and the native report share, for a mutant of the module at this source path.
They're @id@, @operator@, @variant@, @span@, @original@, and @replacement@, in that order.
-}
mutantKeyMembers :: SourcePath -> MutantRecord -> [(Text, Json)]
mutantKeyMembers path mutant =
    [ ("id", JsonString (renderMutantId (mutantRecordId path mutant)))
    , ("operator", JsonString (renderOperatorId (mutantOperator mutant)))
    , ("variant", JsonString (mutantVariant mutant))
    , ("span", spanJson (mutantSpan mutant))
    , ("original", JsonString (mutantOriginal mutant))
    , ("replacement", JsonString (mutantReplacement mutant))
    ]

-- | The id of a mutant of the module at this source path, derived from the path and the record's span, operator, variant, original text, and replacement text.
mutantRecordId :: SourcePath -> MutantRecord -> MutantId
mutantRecordId path mutant =
    mutantIdOf
        MutantKey
            { keyPath = path
            , keySpan = mutantSpan mutant
            , keyOperator = mutantOperator mutant
            , keyVariant = mutantVariant mutant
            , keyOriginal = mutantOriginal mutant
            , keyReplacement = mutantReplacement mutant
            }

{- | The place of a mutant in the order in which the encoder writes a manifest's mutants.
It compares the start line, start column, operator, variant, end line, end column, original text, and replacement text, and texts by code point.
-}
type MutantOrder :: Type
newtype MutantOrder = MutantOrder (Int, Int, Text, Text, Int, Int, Text, Text)
    deriving stock (Eq, Ord)

-- | The place of a mutant in the order of a manifest's mutants, as the key of a sort.
mutantOrder :: MutantRecord -> MutantOrder
mutantOrder mutant =
    MutantOrder
        ( spanStartLine site
        , spanStartColumn site
        , renderOperatorId (mutantOperator mutant)
        , mutantVariant mutant
        , spanEndLine site
        , spanEndColumn site
        , mutantOriginal mutant
        , mutantReplacement mutant
        )
  where
    site :: SourceSpan
    site = mutantSpan mutant

candidateJson :: RejectedCandidate -> Json
candidateJson = JsonObject . candidateMembers

-- | Reconstruct the proposed switch even when the reported source text belongs to a macro.
rejectedCandidateId :: SourcePath -> RejectedCandidate -> Maybe MutantId
rejectedCandidateId path candidate = do
    (original, replacement) <- case candidateReplacement candidate of
        Just written -> Just (candidateOriginal candidate, written)
        Nothing -> do
            swap <- find ((== candidateVariant candidate) . swapVariant) variants
            pure (swapOriginal swap, swapReplacement swap)
    pure (mutantIdOf (MutantKey path (candidateSpan candidate) (candidateOperator candidate) (candidateVariant candidate) original replacement))
  where
    variants = concat [familySwaps family | family <- [minBound .. maxBound :: OperatorFamily], familyName family == renderOperatorId (candidateOperator candidate)]

-- | Encode a rejected candidate with a mutant ID when its replacement is known.
reportedCandidateJson :: SourcePath -> RejectedCandidate -> Json
reportedCandidateJson path candidate = JsonObject (foldMap (\identifier -> [("id", JsonString (renderMutantId identifier))]) (rejectedCandidateId path candidate) <> candidateMembers candidate)

candidateMembers :: RejectedCandidate -> [(Text, Json)]
candidateMembers candidate =
    [ ("operator", JsonString (renderOperatorId (candidateOperator candidate)))
    , ("variant", JsonString (candidateVariant candidate))
    , ("span", spanJson (candidateSpan candidate))
    , ("original", JsonString (candidateOriginal candidate))
    ]
        <> foldMap (\replacement -> [("replacement", JsonString replacement)]) (candidateReplacement candidate)
        <> [("reason", JsonString (renderRejectionReason (candidateReason candidate))), ("detail", JsonString (candidateDetail candidate))]

candidateOrder :: RejectedCandidate -> (Int, Int, Text, Text, Int, Int, Text, Maybe Text, Text, Text)
candidateOrder candidate =
    ( spanStartLine site
    , spanStartColumn site
    , renderOperatorId (candidateOperator candidate)
    , candidateVariant candidate
    , spanEndLine site
    , spanEndColumn site
    , candidateOriginal candidate
    , candidateReplacement candidate
    , renderRejectionReason (candidateReason candidate)
    , candidateDetail candidate
    )
  where
    site :: SourceSpan
    site = candidateSpan candidate

-- | The code of a rejection reason, as the documentation of its constructor gives it.
renderRejectionReason :: RejectionReason -> Text
renderRejectionReason reason = case reason of
    ReplacementNotInScope -> "replacement-not-in-scope"
    ReplacementShadowed -> "replacement-shadowed"
    TypeMismatch -> "type-mismatch"
    CoreLint -> "core-lint"
    DesugarDiagnostic -> "desugar-diagnostic"
    InsideSplice -> "inside-splice"
    OtherFile -> "other-file"
    SpanTextMismatch -> "span-text-mismatch"
    LiteralWitnessUnrecognized -> "literal-witness-unrecognized"
    ReplacementReadsDifferently -> "replacement-reads-differently"
    NoBindingId -> "no-binding-id"
    PartialOccurrence -> "partial-occurrence"
    ExpansionShapeUnrecognized -> "expansion-shape-unrecognized"
    PatternMatchCoverage -> "pattern-match-coverage"
    ValidationException -> "validation-exception"

-- | Reads the code of a rejection reason, the inverse of 'renderRejectionReason', and gives nothing for any text that isn't exactly such a code.
parseRejectionReason :: Text -> Maybe RejectionReason
parseRejectionReason = fromCode renderRejectionReason

-- | The constructor whose code, as the renderer gives it, is exactly this text.
fromCode :: (Bounded reason, Enum reason) => (reason -> Text) -> Text -> Maybe reason
fromCode render code = find ((== code) . render) [minBound .. maxBound]

regionJson :: SkippedRegion -> Json
regionJson region = JsonObject [("span", spanJson (regionSpan region)), ("reason", JsonString (renderSkipReason (regionReason region)))]

regionOrder :: SkippedRegion -> (Int, Int, Int, Int, Text)
regionOrder region = (spanStartLine site, spanStartColumn site, spanEndLine site, spanEndColumn site, renderSkipReason (regionReason region))
  where
    site :: SourceSpan
    site = regionSpan region

-- | The code of a skip reason, as the documentation of its constructor gives it.
renderSkipReason :: SkipReason -> Text
renderSkipReason reason = case reason of
    SpliceOutput -> "splice"
    TemplateQuote -> "quote"
    StaticForm -> "static"
    ArrowNotation -> "arrow"
    GeneratedCode -> "generated"
    UnexpandedDo -> "applicative-do"

-- | Reads the code of a skip reason, the inverse of 'renderSkipReason', and gives nothing for any text that isn't exactly such a code.
parseSkipReason :: Text -> Maybe SkipReason
parseSkipReason = fromCode renderSkipReason

spanJson :: SourceSpan -> Json
spanJson site =
    JsonObject
        [ ("start-line", JsonNumber (spanStartLine site))
        , ("start-column", JsonNumber (spanStartColumn site))
        , ("end-line", JsonNumber (spanEndLine site))
        , ("end-column", JsonNumber (spanEndColumn site))
        ]
