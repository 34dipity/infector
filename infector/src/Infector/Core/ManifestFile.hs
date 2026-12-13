{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The reader of the manifest files that the plugin writes.
It accepts exactly the bytes that the plugin's encoder writes, so the encoder's output alone defines which bytes are a manifest.
-}
module Infector.Core.ManifestFile (
    decodeManifest,
    ManifestDecodeFailure (..),
    MemberStep (..),
    MemberDefect (..),
    JsonType (..),
) where

import Control.Monad ((>=>))
import Data.Aeson (Object, Value (Number, Object), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Scientific (Scientific)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.JsonMembers (
    Defect (AbsentMember, FormatDefect, WrongType),
    Fault (Fault),
    JsonType (ArrayType, IntegerType, ObjectType, StringType),
    MemberStep (ArrayElement, MemberKey),
    arrayOf,
    formatFault,
    integer,
    member,
    memberValue,
    objectOf,
    optionalMember,
    string,
 )
import Infector.Protocol.BooleanProof (ProofInput (LocatedProof, PeerProof, ProofInput))
import Infector.Protocol.Digest (DigestRejection, parseDigest)
import Infector.Protocol.Manifest (
    IgnoreDirective (IgnoreDirective),
    Instrumentation (Instrumentation),
    Manifest (Manifest),
    ModuleOutcome (Instrumented, InternalError),
    MutantRecord (MutantRecord),
    PluginIdentity (PluginIdentity),
    RejectedCandidate (RejectedCandidate),
    SkippedRegion (SkippedRegion),
    SourceFile (SourceFile),
    encodeManifest,
    parseRejectionReason,
    parseSkipReason,
    withIgnoreDirectives,
    withProofInputs,
 )
import Infector.Protocol.MutantIdentity (
    OperatorId,
    OperatorIdRejection,
    SourcePathRejection,
    SourceSpan,
    SpanRejection,
    parseMutantId,
    parseOperatorId,
    parseSourcePath,
    sourceSpan,
 )
import Infector.Protocol.Session (parseSessionDigest)

{- | Reads exactly the bytes that the protocol's @encodeManifest@ writes for some manifest, and returns that manifest.
Each collection keeps the order of the bytes, which is the order that the encoder writes.
The reader checks other bytes in four steps and returns the failure of the first step that they don't pass.
First, the bytes must be one JSON value in UTF-8, or they fail with 'MalformedJson'.
Second, the object must name a supported schema, or decoding fails with 'UnsupportedSchema'.
Third come the members that the encoder writes for the manifest's status and schema.
An instrumented module in schema 5 requires directives and can omit proof inputs.
Missing required fields, incorrect types, and invalid values give 'InvalidMember'.
When more than one member is at fault, the failure names one of them.
Last, the bytes must equal the encoder's bytes for the manifest read, or they fail with 'NonCanonicalEncoding'.
That comparison alone refuses a member that the encoder doesn't write for the status, and members or elements in another order.
It also refuses other whitespace, another notation of a number, and a mutant id that differs from the id derived from the mutant's key.
-}
decodeManifest :: ByteString -> Either ManifestDecodeFailure Manifest
decodeManifest bytes = do
    value <- first (MalformedJson . Text.pack) (eitherDecodeStrict bytes)
    members <- schemaObject value
    manifest <- first invalidMember (manifestHeader members <*> moduleOutcome members)
    canonical bytes manifest

-- | Why bytes aren't a manifest, one constructor for each step of 'decodeManifest'.
type ManifestDecodeFailure :: Type
data ManifestDecodeFailure
    = -- | The bytes aren't one JSON value in UTF-8, with the JSON parser's message.
      MalformedJson Text
    | {- | The value does not identify a supported manifest schema.
      It holds the member's number, or nothing when the member is missing or holds another type, or when the value isn't an object.
      -}
      UnsupportedSchema (Maybe Scientific)
    | -- | The member at the end of this path from the top-level object is at fault for this reason.
      InvalidMember (NonEmpty MemberStep) MemberDefect
    | {- | The bytes read as a manifest, but the encoder writes other bytes for it.
      The number is the zero-based offset of the first byte where the two differ, or the length of the shorter one when it's a prefix of the other.
      -}
      NonCanonicalEncoding Int
    deriving stock (Eq, Show)

-- | What's wrong with a member.
type MemberDefect :: Type
data MemberDefect
    = -- | The object has no member with the last key of the path.
      MissingMember
    | -- | The member holds a value of another JSON type than this one.
      WrongJsonType JsonType
    | -- | The string isn't 16 lowercase hexadecimal digits, as a digest, a session digest, and a mutant id must be.
      InvalidDigest DigestRejection
    | -- | The string isn't a source path that the protocol accepts.
      InvalidSourcePath SourcePathRejection
    | -- | The string isn't an operator id that the protocol accepts.
      InvalidOperatorId OperatorIdRejection
    | -- | The four positions of the span at the end of the path make no span that the protocol accepts.
      InvalidSpan SpanRejection
    | -- | The array of a declaration path is empty.
      EmptyDeclarationPath
    | -- | The string isn't one of the codes that the member may hold.
      UnknownCode Text
    deriving stock (Eq, Show)

-- | The top-level object with a supported schema number.
schemaObject :: Value -> Either ManifestDecodeFailure Object
schemaObject value = case value of
    Object members
        | Just (Number schema) <- KeyMap.lookup "schema" members ->
            if schema `elem` [1, 2, 3, 4, 5] then Right members else Left (UnsupportedSchema (Just schema))
    _ -> Left (UnsupportedSchema Nothing)

-- | The members that every manifest holds before its status, as a manifest that still needs its outcome.
manifestHeader :: Object -> Either MemberFault (ModuleOutcome -> Manifest)
manifestHeader members =
    Manifest
        <$> topLevelMember "plugin" (objectOf pluginIdentity) members
        <*> topLevelMember "session" (digestWith parseSessionDigest) members
        <*> topLevelMember "unit" string members
        <*> topLevelMember "module" string members
        <*> topLevelMember "source" (objectOf sourceFile) members

pluginIdentity :: Object -> Either ValueFault PluginIdentity
pluginIdentity members = PluginIdentity <$> member "version" string members <*> member "build" (digestWith parseDigest) members

sourceFile :: Object -> Either ValueFault SourceFile
sourceFile members = SourceFile <$> member "path" (stringWith (first InvalidSourcePath . parseSourcePath)) members <*> member "hash" (digestWith parseDigest) members

-- | What the plugin did with a module, which decides the members that follow the member @status@.
type Status :: Type
data Status = InstrumentedStatus | InternalErrorStatus

parseStatus :: Text -> Maybe Status
parseStatus text = lookup text [("instrumented", InstrumentedStatus), ("internal-error", InternalErrorStatus)]

-- | The member @status@ and the members that it decides.
moduleOutcome :: Object -> Either MemberFault ModuleOutcome
moduleOutcome members = do
    status <- topLevelMember "status" (code parseStatus) members
    case status of
        InstrumentedStatus -> do
            result <- instrumentation members
            let proven = withProofInputs result . Map.fromList <$> topLevelMember "proofs" (arrayOf (objectOf evidence)) members
            case KeyMap.lookup "schema" members of
                Just (Number 1) -> pure (Instrumented result)
                Just (Number 5) -> do
                    outcome <- if KeyMap.member "proofs" members then proven else pure (Instrumented result)
                    directives <- topLevelMember "ignore-directives" (arrayOf (objectOf directive)) members
                    pure (withIgnoreDirectives directives outcome)
                _ -> proven
        InternalErrorStatus -> InternalError <$> topLevelMember "detail" string members
  where
    directive entry = IgnoreDirective <$> member "span" spanValue entry <*> member "reason" string entry <*> (Set.fromList <$> member "mutants" (arrayOf (digestWith parseMutantId)) entry)
    evidence entry = (,) <$> member "id" (digestWith parseMutantId) entry <*> member "inputs" (arrayOf (objectOf input)) entry
    input :: Object -> Either ValueFault ProofInput
    input fields
        | KeyMap.member "peer" fields =
            PeerProof <$> member "peer" (digestWith parseMutantId) fields <*> member "positions" (arrayOf integer) fields <*> member "peer-positions" (arrayOf integer) fields <*> member "replacement" string fields <*> member "peer-replacement" string fields
    input fields = do
        proof <- if KeyMap.member "positions" fields then LocatedProof <$> member "positions" (arrayOf integer) fields else ProofInput <$> member "occurrences" integer fields
        proof <$> member "original" string fields <*> member "replacement" string fields

instrumentation :: Object -> Either MemberFault Instrumentation
instrumentation members =
    Instrumentation
        <$> topLevelMember "mutants" (arrayOf (objectOf mutantRecord)) members
        <*> topLevelMember "rejected" (arrayOf (objectOf rejectedCandidate)) members
        <*> topLevelMember "skipped-regions" (arrayOf (objectOf skippedRegion)) members

{- | A mutant, whose member @id@ only has to be a mutant id at this step.
The comparison with the encoder's bytes refuses an id that differs from the id derived from the mutant's key.
-}
mutantRecord :: Object -> Either ValueFault MutantRecord
mutantRecord members =
    member "id" (digestWith parseMutantId) members
        *> ( MutantRecord
                <$> member "operator" operatorId members
                <*> member "variant" string members
                <*> member "span" spanValue members
                <*> member "original" string members
                <*> member "replacement" string members
                <*> member "declaration-path" declarationPath members
                <*> member "occurrences" integer members
                <*> optionalMember "boundary-operand" string members
           )

-- | A rejected candidate, whose member @replacement@ alone may be absent.
rejectedCandidate :: Object -> Either ValueFault RejectedCandidate
rejectedCandidate members =
    RejectedCandidate
        <$> member "operator" operatorId members
        <*> member "variant" string members
        <*> member "span" spanValue members
        <*> member "original" string members
        <*> optionalMember "replacement" string members
        <*> member "reason" (code parseRejectionReason) members
        <*> member "detail" string members

skippedRegion :: Object -> Either ValueFault SkippedRegion
skippedRegion members = SkippedRegion <$> member "span" spanValue members <*> member "reason" (code parseSkipReason) members

operatorId :: Value -> Either ValueFault OperatorId
operatorId = stringWith (first InvalidOperatorId . parseOperatorId)

-- | Reads a span whose four positions are integers that make a span that the protocol accepts.
spanValue :: Value -> Either ValueFault SourceSpan
spanValue = objectOf positions >=> first (formatFault . InvalidSpan)
  where
    positions :: Object -> Either ValueFault (Either SpanRejection SourceSpan)
    positions members = sourceSpan <$> member "start-line" integer members <*> member "start-column" integer members <*> member "end-line" integer members <*> member "end-column" integer members

declarationPath :: Value -> Either ValueFault (NonEmpty Text)
declarationPath = arrayOf string >=> maybe (Left (formatFault EmptyDeclarationPath)) Right . nonEmpty

-- | The member at fault at the end of this path from the top-level object, and what's wrong with it.
type MemberFault :: Type
data MemberFault = MemberFault (NonEmpty MemberStep) MemberDefect

-- | A value of a manifest at fault at the end of a path from the value read.
type ValueFault :: Type
type ValueFault = Fault MemberDefect

invalidMember :: MemberFault -> ManifestDecodeFailure
invalidMember (MemberFault path defect) = InvalidMember path defect

-- | Reads the member with this key of the top-level object, which must be present, so that the path of a fault starts with the member's key.
topLevelMember :: Text -> (Value -> Either ValueFault a) -> Object -> Either MemberFault a
topLevelMember key readValue members = first (\(Fault path defect) -> MemberFault (MemberKey key :| path) (memberDefect defect)) (memberValue key readValue members)

memberDefect :: Defect MemberDefect -> MemberDefect
memberDefect defect = case defect of
    AbsentMember -> MissingMember
    WrongType jsonType -> WrongJsonType jsonType
    FormatDefect formatDefect -> formatDefect

-- | Reads a string that this parser accepts.
stringWith :: (Text -> Either MemberDefect a) -> Value -> Either ValueFault a
stringWith parse = string >=> first formatFault . parse

-- | Reads a string of 16 lowercase hexadecimal digits with this parser of the protocol.
digestWith :: (Text -> Either DigestRejection a) -> Value -> Either ValueFault a
digestWith parse = stringWith (first InvalidDigest . parse)

-- | Reads a string that's one of the codes that this parser knows.
code :: (Text -> Maybe a) -> Value -> Either ValueFault a
code parse = stringWith (\text -> maybe (Left (UnknownCode text)) Right (parse text))

-- | The manifest read, when the bytes are exactly the encoder's bytes for it.
canonical :: ByteString -> Manifest -> Either ManifestDecodeFailure Manifest
canonical bytes manifest
    | bytes == encoded = Right manifest
    | otherwise = Left (NonCanonicalEncoding (length (takeWhile id (ByteString.zipWith (==) bytes encoded))))
  where
    encoded :: ByteString
    encoded = encodeManifest manifest
