{-# LANGUAGE DerivingStrategies #-}

-- | What the plugin does with each module that GHC compiles, decided from values that the plugin gathered beforehand.
module Infector.Ghc.ModuleAction (
    PluginFailure (..),
    renderPluginFailure,
    sessionFileOption,
    Instructions (instructionsDigest),
    instructionsFromFile,
    ModuleFacts (..),
    ModuleAction (..),
    MutableModule (..),
    moduleAction,
    InspectionFailure (..),
    renderInspectionFailure,
    checkedSource,
    manifestPath,
    recompilationFingerprint,
) where

import Control.Exception (Exception, IOException, SomeException, displayException)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (intercalate)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Fingerprint (Fingerprint, fingerprintFingerprints, fingerprintString)
import Infector.Protocol.Digest (Digest, digestOf, renderDigest)
import Infector.Protocol.Manifest (
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome,
    PluginIdentity (pluginBuild),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
 )
import Infector.Protocol.MutantIdentity (OperatorIdRejection, SpanRejection)
import Infector.Protocol.Session (
    AbsolutePath,
    Session,
    SessionDecodeFailure,
    SessionDigest,
    decodeSession,
    mutableSourcePath,
    renderAbsolutePath,
    sessionDigest,
 )
import Infector.Protocol.SourceText (SourceText, sourceText)

-- | Why the plugin stops the compilation: it can't read its instructions or write its record.
type PluginFailure :: Type
data PluginFailure
    = -- | The plugin received these options instead of exactly one, the path of the session file.
      WrongOptionCount [String]
    | -- | Reading the session file at this path failed with this exception.
      UnreadableSession FilePath IOException
    | -- | The bytes of the session file at this path don't decode for this reason.
      UndecodableSession FilePath SessionDecodeFailure
    | -- | Writing the manifest at this path failed with this exception.
      UnwritableManifest FilePath IOException
    deriving stock (Show)

-- | The message of the error that stops the compilation, which starts with @infector:@ and names the file at fault.
renderPluginFailure :: PluginFailure -> String
renderPluginFailure failure =
    "infector: " <> case failure of
        WrongOptionCount options -> "expected exactly one plugin option, the path of the session file, but received " <> show (length options) <> ": " <> show options
        UnreadableSession path exception -> "can't read the session file " <> path <> ": " <> displayException exception
        UndecodableSession path reason -> "can't decode the session file " <> path <> ": " <> show reason
        UnwritableManifest path exception -> "can't write the manifest " <> path <> ": " <> displayException exception

-- | The path of the session file, which is the plugin's only option.
sessionFileOption :: [String] -> Either PluginFailure FilePath
sessionFileOption options = case options of
    [path] -> Right path
    _ -> Left (WrongOptionCount options)

-- | A session file that the plugin read and decoded.
type Instructions :: Type
data Instructions = Instructions
    { instructionsDigest :: SessionDigest
    -- ^ The digest of the bytes that the plugin read.
    , instructionsSession :: Session
    }

-- | The instructions that the bytes read from the session file at this path hold.
instructionsFromFile :: FilePath -> ByteString -> Either PluginFailure Instructions
instructionsFromFile path bytes = Instructions (sessionDigest bytes) <$> first (UndecodableSession path) (decodeSession bytes)

-- | What the plugin knows about a module before it decides what to do with it.
type ModuleFacts :: Type
data ModuleFacts = ModuleFacts
    { factUnit :: Text
    -- ^ The id of the unit that compiles the module, as @-this-unit-id@ spells it.
    , factModule :: Text
    -- ^ The module name.
    , factSource :: Maybe AbsolutePath
    {- ^ The canonical path of the module's source file.
    It's absent for a module without a source file, which no mutable set can hold.
    -}
    , factSourceHash :: Digest
    -- ^ The digest of the source file's bytes that GHC keeps for the module.
    }

-- | What the plugin does with a module.
type ModuleAction :: Type
data ModuleAction
    = -- | The module isn't mutable, so the plugin leaves it unchanged and writes no manifest for it.
      LeaveUnchanged
    | -- | The module is mutable, so the plugin inspects it and writes its manifest beside its interface file.
      Inspect MutableModule

-- | A module whose canonical source path is one of the session's mutable files.
type MutableModule :: Type
data MutableModule = MutableModule
    { mutableFile :: AbsolutePath
    -- ^ The canonical path of the module's source file.
    , mutableSourceFile :: SourceFile
    -- ^ The source path that the session holds for the file, and the source hash that GHC keeps for the module.
    , mutableManifest :: ModuleOutcome -> Manifest
    -- ^ The module's manifest with this outcome.
    }

{- | The inspection of a module whose canonical source path is one of the session's mutable files, and nothing for any other module.
The manifest names the source file by the source path that the session holds for it.
-}
moduleAction :: PluginIdentity -> Instructions -> ModuleFacts -> ModuleAction
moduleAction identity instructions facts = maybe LeaveUnchanged Inspect $ do
    file <- factSource facts
    path <- mutableSourcePath (instructionsSession instructions) file
    let source = SourceFile{sourceFilePath = path, sourceFileHash = factSourceHash facts}
    pure
        MutableModule
            { mutableFile = file
            , mutableSourceFile = source
            , mutableManifest = \outcome ->
                Manifest
                    { manifestPlugin = identity
                    , manifestSession = instructionsDigest instructions
                    , manifestUnit = factUnit facts
                    , manifestModule = factModule facts
                    , manifestSource = source
                    , manifestOutcome = outcome
                    }
            }

-- | Why the plugin leaves a mutable module unchanged and records an internal error in its manifest.
type InspectionFailure :: Type
data InspectionFailure
    = -- | Reading the source file at this canonical path again failed with this exception.
      UnreadableSource AbsolutePath IOException
    | -- | The bytes read again from the source file at this canonical path have this digest, which differs from the source hash.
      ChangedSource AbsolutePath Digest
    | -- | The bytes read again from the source file at this canonical path aren't UTF-8.
      UndecodableSource AbsolutePath
    | -- | The id of an operator that the plugin embeds isn't an operator id for this reason.
      InvalidOperator OperatorIdRejection
    | -- | The start line, the start column, the end line, and the end column of a candidate's span in the named file make no source span for this reason.
      UnrepresentableSpan Text Int Int Int Int SpanRejection
    | -- | The type checker reported these rendered errors while the plugin inspected or rewrote the module.
      TypecheckerErrors [String]
    | -- | Core Lint reported these rendered errors for the Core that the plugin built for the binding with this name.
      IllTypedBinding String String
    | -- | The Core that the plugin built for the binding with this name has the first rendered type, and the binder has the second.
      MistypedBinding String String String
    | -- | Inspecting or rewriting the module raised this exception.
      UnexpectedException SomeException
    deriving stock (Show)

instance Exception InspectionFailure

-- | The detail that the manifest records for the failure, which names the stage that failed and is never empty.
renderInspectionFailure :: InspectionFailure -> Text
renderInspectionFailure failure = Text.pack $ case failure of
    UnreadableSource file exception -> "can't read the source file " <> rendered file <> " again: " <> displayException exception
    ChangedSource file digest -> "the source file " <> rendered file <> " changed after GHC hashed it: its bytes now have the digest " <> Text.unpack (renderDigest digest)
    UndecodableSource file -> "the source file " <> rendered file <> " isn't UTF-8"
    InvalidOperator rejection -> "the id of an embedded operator is invalid: " <> show rejection
    UnrepresentableSpan file startLine startColumn endLine endColumn rejection ->
        "the span of a candidate in " <> Text.unpack file <> " from " <> position startLine startColumn <> " to " <> position endLine endColumn <> " is no source span: " <> show rejection
    TypecheckerErrors errors -> "the type checker reported errors while the plugin inspected the module: " <> intercalate "; " errors
    IllTypedBinding binder errors -> "Core Lint rejected the Core that the plugin built for the binding " <> binder <> ": " <> errors
    MistypedBinding binder built declared -> "the Core that the plugin built for the binding " <> binder <> " has the type " <> built <> ", and the binder has the type " <> declared
    UnexpectedException exception -> "inspecting the module raised an exception: " <> displayException exception
  where
    rendered :: AbsolutePath -> String
    rendered = Text.unpack . renderAbsolutePath

    position :: Int -> Int -> String
    position line column = show line <> ":" <> show column

{- | The text of the bytes that the plugin read again from a mutable module's source file.
The digest of the bytes must equal the source hash that GHC keeps for the module, and the bytes must be UTF-8.
-}
checkedSource :: MutableModule -> ByteString -> Either InspectionFailure SourceText
checkedSource target bytes
    | digestOf bytes /= sourceFileHash (mutableSourceFile target) = Left (ChangedSource (mutableFile target) (digestOf bytes))
    | otherwise = maybe (Left (UndecodableSource (mutableFile target))) Right (sourceText bytes)

-- | The path of a module's manifest: its interface path with @.infector.json@ appended.
manifestPath :: FilePath -> FilePath
manifestPath interface = interface <> ".infector.json"

{- | The fingerprint that GHC compares to decide whether a module compiles again, which GHC asks for without naming a module.
It covers the identity's build fingerprint and every option in order.
It leaves the catalog out, since the product's catalog is part of the plugin's build.
A caller who varies the catalog under one identity must thus use a fresh output directory.
-}
recompilationFingerprint :: PluginIdentity -> [String] -> Fingerprint
recompilationFingerprint identity options = fingerprintFingerprints (map fingerprintString (Text.unpack (renderDigest (pluginBuild identity)) : options))
