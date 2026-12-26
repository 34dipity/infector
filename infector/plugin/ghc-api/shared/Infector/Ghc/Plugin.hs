{-# LANGUAGE OverloadedStrings #-}

-- | The plugin record for GHC 9.14, the one place where the plugin meets the @ghc@ library.
module Infector.Ghc.Plugin (
    Plugin,
    mkPlugin,
    mkCatalogPlugin,
    mkModulePlugin,
) where

import Control.Exception (SomeAsyncException, SomeException (SomeException), bracketOnError, displayException, evaluate, fromException, throwIO, try, tryJust)
import Control.Monad (when, (<$!>))
import Control.Monad.IO.Class (liftIO)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isAlphaNum)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Data (Data, cast, gmapQ)
import Data.Dynamic (fromDynamic, toDyn)
import Data.Kind (Type)
import Data.List (find, isInfixOf, sort)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Typeable (Proxy (Proxy), typeRep)

import GHC.Builtin.Names (gHC_CLASSES, gHC_INTERNAL_BASE, toAnnotationWrapperName)
import GHC.Core (CoreExpr)
import GHC.Core.DataCon (dataConWorkId)
import GHC.Core.FVs (exprFreeVarsList)
import GHC.Core.Lint (LintConfig (l_flags), LintFlags (lf_check_fixed_rep), lintExpr)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCon (TyCon)
import GHC.Core.Utils (exprType)
import GHC.Data.FastString (unpackFS)
import GHC.Data.IOEnv (getEnv, runIOEnv)
import GHC.Data.Strict qualified as Strict
import GHC.Data.StringBuffer (StringBuffer (cur, len), lexemeToString)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.Config.Parser (initParserOpts)
import GHC.Driver.DynFlags (DynFlags (pluginModNameOpts), getDynFlags, initSDocContext)
import GHC.Driver.Env (HscEnv (hsc_dflags, hsc_plugins))
import GHC.Driver.Plugins (CommandLineOption, ExternalPlugin (epModule, epPlugin), Plugin (driverPlugin, installCoreToDos, pluginRecompile, renamedResultAction, spliceRunAction, typeCheckResultAction), PluginRecompile (MaybeRecompile), PluginWithArgs (paArguments, paPlugin), Plugins (externalPlugins), defaultPlugin, keepRenamedSource, purePlugin)
import GHC.Driver.Session (GeneralFlag (Opt_Pp), gopt, xopt)
import GHC.Hs (GhcRn, GhcTc, HsExpr, HsGroup, LHsBind, LHsExpr, LMatch)
import GHC.Hs.Utils (CollectFlag (CollNoDictBinders), collectPatsBinders)
import GHC.HsToCore.Expr (dsLExpr)
import GHC.HsToCore.Monad (initDsTc)
import GHC.Iface.Env (lookupOrig)
import GHC.LanguageExtensions (Extension (Cpp, LexicalNegation))
import GHC.Parser.Annotation (getLocA)
import GHC.Parser.Lexer (ParserOpts)
import GHC.Tc.Errors.Types (TcRnMessage)
import GHC.Tc.Types (TcGblEnv (tcg_binds, tcg_mod, tcg_rdr_env, tcg_rn_decls, tcg_tcs, tcg_th_state), TcM)
import GHC.Tc.Types.TcRef (TcRef)
import GHC.Tc.Utils.Env (tcLookupDataCon, tcLookupId)
import GHC.Tc.Utils.Monad (addDependentFiles, getGblEnv, getNamePprCtx, getTopEnv, newTcRef, readTcRef, tryTc, updTcRef, writeTcRef)
import GHC.Types.Error (Messages, getErrorMessages)
import GHC.Types.GREInfo (GREInfo)
import GHC.Types.Name (Name, getOccName, isInternalName, isVarName, nameModule_maybe)
import GHC.Types.Name.Occurrence (isDataOcc, mkVarOcc, occNameString)
import GHC.Types.Name.Reader (FieldsOrSelectors (WantNormal), LookupGRE (LookupRdrName), RdrName (Qual), WhichGREs (RelevantGREs, SameNameSpace, includeFieldSelectors, lookupTyConsAsWell, lookupVariablesForFields), greName, greRdrNames, lookupGRE, lookupGRE_Name, mkRdrQual, mkRdrUnqual)
import GHC.Types.SrcLoc (BufPos (bufPos), BufSpan (bufSpanEnd, bufSpanStart), GenLocated (L), RealSrcSpan, SrcSpan (RealSrcSpan), containsSpan, getLoc, mkRealSrcLoc, mkRealSrcSpan, realSrcSpanEnd, srcSpanEndCol, srcSpanEndLine, srcSpanFile, srcSpanStartCol, srcSpanStartLine)
import GHC.Types.Var (Id, varName)
import GHC.Unit.Module (ModuleName)
import GHC.Unit.Module.Location (ml_hs_file)
import GHC.Unit.Module.ModSummary (ModSummary (ms_hs_hash, ms_hspp_buf, ms_hspp_opts, ms_location), msHiFilePath, ms_mod_name, ms_unitid)
import GHC.Unit.Types (Module, moduleName, unitIdString)
import GHC.Utils.Error (pprMsgEnvelopeBagWithLocDefault)
import GHC.Utils.Outputable (Depth (AllTheWay), defaultSDocContext, mkUserStyle, renderWithContext)
import GHC.Utils.Panic (GhcException (ProgramError), throwGhcExceptionIO)
import Infector.Ghc.Ast (ConditionPosition (FunctionArgument), Occurrence (occurrenceBooleanFixityConflict, occurrenceDeclarations, occurrenceName, occurrenceNameSpan, occurrenceNode, occurrencePatternInput, occurrenceRightSectionOperator), Visitor (Visitor), booleanOperands, boundaryOperand, rewriteOccurrences)
import Infector.Ghc.BooleanRegion (conditionPairs, guardedTree, proofEnvironment, regionInputs, ruleScope, scalarEvidence, sourceRegion)
import Infector.Ghc.CandidateDecision (
    CandidateDecision (Reject, Switch),
    CandidateFacts (
        CandidateFacts,
        candidateBooleanFixityConflict,
        candidateBoundaryOperand,
        candidateBufferSpan,
        candidateDeclarations,
        candidateEndColumn,
        candidateEndLine,
        candidateFactVariant,
        candidateFile,
        candidateInOwnFile,
        candidateLexedSource,
        candidateLexicalNegation,
        candidateParserOptions,
        candidateReplacementBound,
        candidateReplacementEntities,
        candidateRightSectionOperator,
        candidateStartColumn,
        candidateStartLine
    ),
    ScopedEntity (ScopedEntity, entityIsReplacement),
    Variant (Variant, replacementText, variantName),
    decideCandidate,
    instrumentation,
    rejectedSwitch,
 )
import Infector.Ghc.Catalog (Catalog (catalogFamily, catalogOperator, catalogVariants), CatalogName (catalogModule, catalogOccurrence), CatalogVariant (variantId, variantOriginal, variantReplacement))
import Infector.Ghc.ExpressionForm (TypedForm (Application, Variable, Wrapped))
import Infector.Ghc.IgnoreDirectives (ignoreDirectives)
import Infector.Ghc.MethodDeclarations (methodDeclarations)
import Infector.Ghc.ModuleAction (
    InspectionFailure (InvalidOperator, TypecheckerErrors, UnexpectedException, UnreadableSource, UnrepresentableSpan),
    Instructions (instructionsDigest),
    ModuleAction (Inspect, LeaveUnchanged),
    ModuleFacts (ModuleFacts, factModule, factSource, factSourceHash, factUnit),
    MutableModule (mutableFile, mutableManifest, mutableSourceFile),
    PluginFailure (UnreadableSession, UnwritableManifest),
    checkedSource,
    instructionsFromFile,
    manifestPath,
    moduleAction,
    recompilationFingerprint,
    renderInspectionFailure,
    renderPluginFailure,
    sessionFileOption,
 )
import Infector.Ghc.MutationOffsets (installMutationOffsets)
import Infector.Ghc.Preprocessed (SourceBuffer, confirmsReplacement, positionFailure, sourceBuffer, sourceFileAt)
import Infector.Ghc.Switch (guardBindings, negateCondition, newGuard, replacementUse, switchCondition, switchOccurrence)
import Infector.Ghc.Syntax (equationPatterns, moduleBindings, typedForm)
import Infector.Ghc.WrittenName (opensLayout)
import Infector.Protocol.BooleanProof (ProofInput (PeerProof), certifiesPair, certifiesPositions, encodeRuleScope, provesRegion)
import Infector.Protocol.Digest (fingerprintDigest)
import Infector.Protocol.Manifest (
    Instrumentation (instrumentationMutants, instrumentationSkippedRegions),
    ModuleOutcome (InternalError),
    MutantRecord (mutantOccurrences),
    PluginIdentity (pluginBuild),
    RejectedCandidate (RejectedCandidate),
    RejectionReason (CoreLint, DesugarDiagnostic, OtherFile, PatternMatchCoverage, ReplacementNotInScope, ReplacementShadowed, SpanTextMismatch, TypeMismatch, ValidationException),
    SkipReason (SpliceOutput),
    SkippedRegion (SkippedRegion),
    SourceFile (sourceFilePath),
    encodeManifest,
    mutantRecordId,
    withIgnoreDirectives,
    withProofInputs,
 )
import Infector.Protocol.MutantIdentity (MutantId, MutantKey (MutantKey, keyOperator, keyOriginal, keyReplacement, keySpan, keyVariant), OperatorId, SourceSpan, SpanRejection, mutantIdOf, parseOperatorId, renderOperatorId, sourceSpan, spanEndColumn, spanEndLine, spanStartColumn, spanStartLine)
import Infector.Protocol.OperatorCatalog (OperatorFamily (ConditionNegation), usesComparisonOperand)
import Infector.Protocol.Session (AbsolutePath, parseAbsolutePath, renderAbsolutePath, requireModuleOption)
import Infector.Protocol.SourceText (SourceText, spanContext, spanText)
import Language.Haskell.Syntax.Module.Name (mkModuleName, moduleNameString)
import System.Directory (canonicalizePath, createDirectoryIfMissing, removeFile, renameFile)
import System.FilePath (takeDirectory, takeFileName)
import System.IO (Handle, hClose, openBinaryTempFileWithDefaultPermissions)

{- | The plugin with this catalog and this identity.
It switches the variants of the catalog's operator and no other occurrence, so the product's plugin is this function applied to the product's catalog.
A test gives it a catalog of its own, and every behaviour that the product's catalog shows holds for the variants of another catalog alike.

The last check validates a candidate that passes every check of @decideCandidate@.
The plugin desugars the original occurrence and the replacement occurrence alone, each with the occurrence's wrapper.
When both desugarings succeed, it runs Core Lint with the fragment's free variables in scope, and it compares the two Core types.
Lint checks the original first and the replacement only when the original passes.
It desugars the replacement also when the original fails, so each candidate costs two desugarings and up to two Lint passes.
The first step that fails, in the order of desugaring, Lint, and comparison, gives the reason.
A desugaring that fails gives @desugar-diagnostic@, a Lint that fails gives @core-lint@, and two Core types that differ give @type-mismatch@.
Each such entry holds the operator as its original text and the replacement's text, with an empty detail, so no name that the compiler generated reaches the manifest.
A step that throws a synchronous exception gives @validation-exception@, whose detail names the step and holds the exception's text.
A rejected candidate never fails the user's build, and its id activates nothing.
A named plugin takes the session file path as its only option.
The external loader also passes @--require-module-option@ and honors the module's session option.
It stops the compilation with a message that starts with @infector:@ when it can't read its option, read or decode that file, or write a manifest.
It writes a manifest for each enabled module whose canonical source path is in the session's mutable set.
Every other failure while it inspects a mutable module leaves the module unchanged, and the manifest records it as an internal error.
The active plugin fingerprints its options and its build identity.
A cleared session uses GHC's pure plugin recompilation result.
-}
mkPlugin :: Catalog -> PluginIdentity -> Plugin
mkPlugin catalog = mkCatalogPlugin [catalog]

-- | Use the supplied catalog for every module the compiler instruments.
mkCatalogPlugin :: [Catalog] -> PluginIdentity -> Plugin
mkCatalogPlugin = mkModulePlugin . const

-- | Resolve type-dependent alternatives from the declarations of the module under inspection.
mkModulePlugin :: ([TyCon] -> [Catalog]) -> PluginIdentity -> Plugin
mkModulePlugin catalog identity =
    defaultPlugin
        { driverPlugin = \options env -> pure (sessionRecompilation options env)
        , installCoreToDos = installMutationOffsets
        , renamedResultAction = keepRenamedSource
        , spliceRunAction = const recordSpliceRun
        , typeCheckResultAction = \options summary env -> recordModule (catalog (tcg_tcs env)) identity options summary env
        , pluginRecompile = pure . MaybeRecompile . recompilationFingerprint identity
        }

-- | The spans of the expressions that the module's splices and quasi-quotes ran so far.
type SpliceRuns :: Type
newtype SpliceRuns = SpliceRuns [RealSrcSpan]

{- | Keeps the span of the expression that a splice runs, which GHC gives to every node of the splice's output, in the module's Template Haskell state.
GHC also runs the expression of an @ANN@ pragma through this action, as an application of @toAnnotationWrapper@ below the wrapper of its dictionaries.
Such a run generates no code, so the action keeps no span for it.
-}
recordSpliceRun :: LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
recordSpliceRun expression@(L _ run)
    | annotates run = pure expression
    | otherwise = do
        env <- getGblEnv
        known <- spliceRuns env
        updTcRef (tcg_th_state env) (Map.insert (typeRep (Proxy @SpliceRuns)) (toDyn (SpliceRuns ([site | RealSrcSpan site _ <- [getLocA expression]] <> known))))
        pure expression
  where
    annotates :: HsExpr GhcTc -> Bool
    annotates node = case typedForm node of
        Wrapped _ inner -> annotates inner
        Application _ (L _ applied) _ -> annotates applied
        Variable identifier -> varName identifier == toAnnotationWrapperName
        _ -> False

spliceRuns :: TcGblEnv -> TcM [RealSrcSpan]
spliceRuns env = do
    state <- readTcRef (tcg_th_state env)
    pure (maybe [] (\(SpliceRuns sites) -> sites) (fromDynamic =<< Map.lookup (typeRep (Proxy @SpliceRuns)) state))

-- | Whether the span lies in the expression that one of these splices ran, widened to the left by the columns of a typed splice's dollar signs, where its outermost node starts.
spliceOutput :: Int -> [RealSrcSpan] -> SrcSpan -> Bool
spliceOutput margin runs (RealSrcSpan site _) = any ((`containsSpan` site) . widened) runs
  where
    widened run = mkRealSrcSpan (mkRealSrcLoc (srcSpanFile run) (srcSpanStartLine run) (max 1 (srcSpanStartCol run - margin))) (realSrcSpanEnd run)
spliceOutput _ _ _ = False

-- | GHC checks external plugin arguments separately from the module options cleared by @-fclear-plugins@.
sessionRecompilation :: [CommandLineOption] -> HscEnv -> HscEnv
sessionRecompilation options env
    | [mode, path] <- options
    , mode == requireModuleOption
    , not (hasSessionOption path (hsc_dflags env)) =
        env{hsc_plugins = plugins{externalPlugins = map markDisabled (externalPlugins plugins)}}
    | otherwise = env
  where
    plugins = hsc_plugins env
    markDisabled external
        | epModule external == "Infector.Plugin"
        , paArguments loaded == options =
            external{epPlugin = loaded{paPlugin = (paPlugin loaded){pluginRecompile = purePlugin}}}
        | otherwise = external
      where
        loaded = epPlugin external

hasSessionOption :: FilePath -> DynFlags -> Bool
hasSessionOption path flags = (mkModuleName "Infector.Plugin", path) `elem` pluginModNameOpts flags

-- | Reads the plugin's instructions, gathers the facts about the module, and performs what 'moduleAction' decides.
recordModule :: [Catalog] -> PluginIdentity -> [CommandLineOption] -> ModSummary -> TcGblEnv -> TcM TcGblEnv
recordModule catalog identity options summary env = do
    let (sessionOptions, enabled) = case options of
            [mode, path] | mode == requireModuleOption -> ([path], hasSessionOption path (ms_hspp_opts summary))
            _ -> (options, True)
        output = manifestPath (msHiFilePath summary)
    instructions <- liftIO (readInstructions sessionOptions)
    compiler <- getTopEnv
    case ruleScope (ms_hspp_opts summary) compiler env of
        Just scope | enabled -> do
            let proofFile = msHiFilePath summary <> ".infector-rules"
            liftIO (writeManifest proofFile (encodeRuleScope (pluginBuild identity) (instructionsDigest instructions) scope))
            dependency <- liftIO (canonicalizePath proofFile)
            addDependentFiles [dependency]
        _ -> pure ()
    facts <- liftIO (moduleFacts summary)
    case moduleAction identity instructions facts of
        LeaveUnchanged -> pure env
        Inspect _ | not enabled -> pure env
        Inspect target -> do
            inspected <- absorbing (inspect catalog target summary env)
            let (result, manifest) = either (\failure -> (env, encodeManifest (mutableManifest target (InternalError (renderInspectionFailure failure))))) id inspected
            liftIO (writeManifest output manifest)
            dependency <- liftIO (canonicalizePath output)
            addDependentFiles [dependency]
            pure result

{- | The module after the plugin's inspection, and the bytes of its manifest, both evaluated.
The plugin reads the module's source file again and checks it before it looks at the module.
It compares the buffer that GHC lexed, when the summary holds one, with that text.
The summary supplies the parser options for the module's source.
It switches each accepted candidate, and it adds the module's probe and the guard of each mutant when it switched any.
-}
inspect :: [Catalog] -> MutableModule -> ModSummary -> TcGblEnv -> TcM (TcGblEnv, ByteString)
inspect catalog target summary env = do
    bytes <- liftIO (readSource (mutableFile target))
    text <- orAbsorb (checkedSource target bytes)
    variants <- concat <$> traverse (resolveCatalog env) catalog
    compiler <- getTopEnv
    files <- newTcRef Map.empty
    decisions <- newTcRef []
    guards <- newTcRef Map.empty
    guardNames <- newTcRef Map.empty
    proofInputs <- newTcRef Map.empty
    pairInputs <- newTcRef Map.empty
    unentered <- newTcRef []
    let byOriginal = foldr (\variant -> Map.insertWith (++) (resolvedOriginal variant) [variant]) Map.empty variants
        alternativeKey variant = (resolvedOperator variant, variantName (resolvedDecision variant), resolvedReplacement variant)
        inspection =
            Inspection
                { inspectionModule = target
                , inspectionOwner = tcg_mod env
                , inspectionText = text
                , inspectionLexedSource = lexedSource bytes summary
                , inspectionCompiler = compiler
                , inspectionFlags = ms_hspp_opts summary
                , inspectionLexicalNegation = xopt LexicalNegation (ms_hspp_opts summary)
                , inspectionVariants = Map.map (nubOrdOn alternativeKey) byOriginal
                , inspectionFiles = files
                , inspectionDecisions = decisions
                , inspectionGuardNames = guardNames
                , inspectionGuards = guards
                }
    names <- getNamePprCtx
    let context = initSDocContext (ms_hspp_opts summary) (mkUserStyle names AllTheWay)
        methods = foldMap (methodDeclarations context) (tcg_rn_decls env)
        patterns = foldMap renamedPatternBindings (tcg_rn_decls env)
    condition <- traverse (conditionNames env) (find ((== ConditionNegation) . catalogFamily) catalog)
    runs <- spliceRuns env
    let operands = maybe (const Nothing) booleanOperands (tcg_rn_decls env)
        canProve = proofEnvironment (ms_hspp_opts summary) compiler env
        scalars = scalarEvidence (ms_hspp_opts summary) env
        recognize = sourceRegion scalars
        proofRegion :: (a -> Maybe (LHsExpr GhcTc)) -> a -> Maybe (TcM a -> TcM a)
        proofRegion project node
            | canProve = do
                original <- recognize =<< project node
                pure $ \descend -> do
                    outside <- readTcRef proofInputs
                    writeTcRef proofInputs Map.empty
                    rewritten <- descend
                    switches <- readTcRef guardNames
                    children <- readTcRef proofInputs
                    let parents = Map.fromList [(key, [term]) | expression <- maybe [] pure (project rewritten), (key, term) <- regionInputs switches original expression, provesRegion term]
                    writeTcRef proofInputs (Map.unionWith (<>) outside (Map.union parents children))
                    pure rewritten
            | otherwise = Nothing
        region node
            | spliceOutput 2 runs (getLocA node) = Just (const (pure node))
            | otherwise = proofRegion Just node
        rewrite declaration =
            let bound = declarationSpellings patterns declaration
                predicate = case condition of
                    Nothing -> \_ _ _ _ rewritten -> pure rewritten
                    Just names' -> \declarations coverage form node body -> do
                        result <- visitPredicate inspection names' bound declarations coverage form node body
                        when canProve $ do
                            switches <- readTcRef guardNames
                            let pairs = conditionPairs scalars switches node result
                            updTcRef pairInputs (Map.unionWith (<>) (Map.fromListWith (<>) [(key, [term]) | (key, term) <- pairs]))
                        pure result
             in rewriteOccurrences methods (Visitor (visitOccurrence inspection bound) region (proofRegion guardedTree) (maybe (const Nothing) (const operands) condition) (\declarations coverage form node body -> if spliceOutput 0 runs (getLocA node) then pure body else predicate declarations coverage form node body) (\reason site -> updTcRef unentered ((reason, site) :))) declaration
    rewritten <- traverse rewrite (tcg_binds env)
    switched <- Map.toList . fmap fst <$> readTcRef guards
    result <-
        if null switched
            then pure env
            else (\added -> env{tcg_binds = rewritten <> moduleBindings added}) <$!> guardBindings (tcg_mod env) switched
    decided <- reverse <$> readTcRef decisions
    evidence <- readTcRef proofInputs
    peers <- readTcRef pairInputs
    forms <- readTcRef unentered
    skipped <- catMaybes <$> traverse (skippedRegion inspection) (nubOrdOn (first fromEnum) (map (SpliceOutput,) runs <> [(reason, site) | (reason, RealSrcSpan site _) <- forms]))
    let records = (instrumentation decided){instrumentationSkippedRegions = skipped}
        file = sourceFilePath (mutableSourceFile target)
        originalProofs
            | Map.null evidence = Map.empty
            | otherwise = Map.fromList [(key, inputs) | record <- instrumentationMutants records, let key = mutantRecordId file record, Just inputs <- [Map.lookup key evidence], certifiesPositions (mutantOccurrences record) inputs]
        counts = Map.fromList [(mutantRecordId file record, mutantOccurrences record) | record <- instrumentationMutants records]
        complete key terms = [w | w@(PeerProof peer _ _ _ _) <- terms, Just left <- [Map.lookup key counts], Just right <- [Map.lookup peer counts], certifiesPair peer left right terms]
        proofs = Map.unionWith (<>) originalProofs (Map.filter (not . null) (Map.mapWithKey complete peers))
        buffer = inspectionLexedSource inspection
    directives <- ignoreDirectives (\path line -> inOwnFile inspection (Text.unpack (sourceFileAt buffer path line))) summary buffer text (tcg_rn_decls env) file (instrumentationMutants records)
    manifest <- liftIO (evaluate (encodeManifest (mutableManifest target (withIgnoreDirectives directives (withProofInputs records proofs)))))
    pure (result, manifest)

-- | The skipped region of a span that the plugin left for this reason, if the span stands in the module's own source file.
skippedRegion :: Inspection -> (SkipReason, RealSrcSpan) -> TcM (Maybe SkippedRegion)
skippedRegion inspection (reason, run) = do
    let (file, a, b, c, d) = (Text.pack (unpackFS (srcSpanFile run)), srcSpanStartLine run, srcSpanStartCol run, srcSpanEndLine run, srcSpanEndCol run)
    own <- inOwnFile inspection (Text.unpack (sourceFileAt (inspectionLexedSource inspection) file a))
    site <- orAbsorb (first (UnrepresentableSpan file a b c d) (sourceSpan a b c d))
    pure (if own then Just (SkippedRegion site reason) else Nothing)

-- | What the visit of each use of an identifier needs and collects while the plugin inspects a module.
type Inspection :: Type
data Inspection = Inspection
    { inspectionModule :: MutableModule
    , inspectionOwner :: Module
    -- ^ The module that GHC compiles, which owns every binding that the plugin adds.
    , inspectionText :: SourceText
    -- ^ The text of the module's source file.
    , inspectionLexicalNegation :: Bool
    -- ^ Whether the module enables @LexicalNegation@.
    , inspectionLexedSource :: SourceBuffer
    , inspectionCompiler :: HscEnv
    , inspectionFlags :: DynFlags
    , inspectionVariants :: Map Name [ResolvedVariant]
    -- ^ The alternatives for each original name, in catalog order.
    , inspectionFiles :: TcRef (Map FilePath Bool)
    -- ^ Whether each path that a candidate's span held names the module's own source file.
    , inspectionDecisions :: TcRef [CandidateDecision]
    -- ^ The decisions about the candidates so far in reverse order, each recorded after the plugin carried it out.
    , inspectionGuardNames :: TcRef (Map Name MutantId)
    , inspectionGuards :: TcRef (Map MutantId (Id, Int))
    -- ^ The guard of each mutant that the plugin switched so far.
    }

{- | A variant of the catalog with the names of its two methods and the entities that its replacement's spelling names in the module.
The original and the replacement resolve through their module and name.
-}
type ResolvedVariant :: Type
data ResolvedVariant = ResolvedVariant
    { resolvedOperator :: OperatorId
    , resolvedDecision :: Variant
    -- ^ The variant in the form that the decision reads.
    , resolvedOriginal :: Name
    , resolvedReplacement :: Name
    , resolvedReplacementEntities :: Maybe ModuleName -> [ScopedEntity]
    }

-- | Resolve catalog names in the module that GHC compiles.
resolveCatalog :: TcGblEnv -> Catalog -> TcM [ResolvedVariant]
resolveCatalog env catalog = do
    operator <- orAbsorb (first InvalidOperator (parseOperatorId (catalogOperator catalog)))
    traverse (resolvedVariant env operator) (catalogVariants catalog)

resolvedVariant :: TcGblEnv -> OperatorId -> CatalogVariant -> TcM ResolvedVariant
resolvedVariant env operator variant = do
    original <- resolve (variantOriginal variant)
    replacement <- resolve (variantReplacement variant)
    pure
        ResolvedVariant
            { resolvedOperator = operator
            , resolvedDecision = Variant (variantId variant) (spelling original) (spelling replacement)
            , resolvedOriginal = original
            , resolvedReplacement = replacement
            , resolvedReplacementEntities = scopedEntities env replacement
            }
  where
    resolve :: CatalogName -> TcM Name
    resolve name = lookupOrig (catalogModule name) (catalogOccurrence name)
    spelling :: Name -> Text.Text
    spelling = Text.pack . occNameString . getOccName

-- | The actual Boolean functions and the source spellings that resolve uniquely to Prelude's negation.
type ConditionNames :: Type
data ConditionNames = ConditionNames OperatorId Id Id [Text.Text]

conditionNames :: TcGblEnv -> Catalog -> TcM ConditionNames
conditionNames env catalog = do
    name <- lookupOrig gHC_CLASSES (mkVarOcc "not")
    negation <- tcLookupId name
    identity <- tcLookupId =<< lookupOrig gHC_INTERNAL_BASE (mkVarOcc "id")
    operator <- orAbsorb (first InvalidOperator (parseOperatorId (catalogOperator catalog)))
    let aliases = [qualifier | Just entry <- [lookupGRE_Name (tcg_rdr_env env) name], Qual qualifier _ <- greRdrNames entry]
        available qualifier = case scopedEntities env name qualifier of
            [entity] -> entityIsReplacement entity
            _ -> False
        spellings = ["not" | available Nothing] <> sort [Text.pack (moduleNameString qualifier) <> ".not" | qualifier <- aliases, available (Just qualifier)]
    pure (ConditionNames operator negation identity spellings)

visitPredicate :: Inspection -> ConditionNames -> Set String -> NonEmpty Text.Text -> Bool -> ConditionPosition -> LHsExpr GhcTc -> LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
visitPredicate inspection (ConditionNames operator negation identity spellings) bound declarations coverage form node rewritten
    | RealSrcSpan location buffered <- getLocA node = do
        let file = Text.pack (unpackFS (srcSpanFile location))
            buffer = inspectionLexedSource inspection
            source = inspectionText inspection
            a = srcSpanStartLine location
            b = srcSpanStartCol location
            c = srcSpanEndLine location
            d = srcSpanEndCol location
            offsets = case buffered of
                Strict.Just pos -> Just (bufPos (bufSpanStart pos), bufPos (bufSpanEnd pos))
                Strict.Nothing -> Nothing
        site <- orAbsorb (first (UnrepresentableSpan file a b c d) (sourceSpan a b c d))
        own <- inOwnFile inspection (Text.unpack (sourceFileAt buffer file a))
        let found = spanText source site
            original = fromMaybe "" found
            spelling = find (\name -> name /= "not" || Set.notMember "not" bound) spellings
            replacement = conditionReplacement (initParserOpts (inspectionFlags inspection)) form site (fromMaybe ("", "") (spanContext source site)) (fromMaybe "not" spelling) original
            key = MutantKey (sourceFilePath (mutableSourceFile (inspectionModule inspection))) site operator "" original replacement
            refuse reason detail written = Reject (RejectedCandidate operator "" site original written reason detail)
            decision
                | not own = Just (refuse OtherFile file Nothing)
                | Nothing <- found = Just (refuse SpanTextMismatch "" Nothing)
                | Just why <- positionFailure buffer source file site offsets original = Just (refuse SpanTextMismatch why Nothing)
                | Nothing <- spelling = Just (refuse (if null spellings then ReplacementNotInScope else ReplacementShadowed) "" (Just replacement))
                | coverage = Just (rejectedSwitch PatternMatchCoverage key)
                | otherwise = Nothing
        (record, result) <- case decision of
            Just rejection -> pure (rejection, rewritten)
            Nothing -> do
                verified <- liftIO (replayed (confirmsReplacement buffer (inspectionCompiler inspection) (inspectionFlags inspection) file source site original replacement))
                case verified of
                    Right True -> do
                        rejection <- validateExpressions node (negateCondition negation node)
                        case rejection of
                            Just (reason, detail) -> pure (refuse reason (Text.pack detail) (Just replacement), rewritten)
                            Nothing -> do
                                guard <- guardOf inspection (mutantIdOf key)
                                pure (Switch key declarations Nothing, switchCondition guard negation identity rewritten)
                    Right False -> pure (refuse SpanTextMismatch "preprocessed replacement" (Just replacement), rewritten)
                    Left exception -> pure (refuse ValidationException (Text.pack (raised "preprocessing the replacement" exception)) (Just replacement), rewritten)
        updTcRef (inspectionDecisions inspection) (record :)
        pure result
    | otherwise = pure rewritten

-- | Keep the columns of layout-sensitive code on either side of the new parentheses.
conditionReplacement :: ParserOpts -> ConditionPosition -> SourceSpan -> (Text.Text, Text.Text) -> Text.Text -> Text.Text -> Text.Text
conditionReplacement options form site (prefix, suffix) name original =
    opening <> name <> " (" <> before <> original <> after <> closing
  where
    grouped = form == FunctionArgument || maybe False (identifier . snd) (Text.unsnoc prefix)
    opening, closing :: Text.Text
    (opening, closing) = if grouped then ("(", "))") else ("", ")")
    before
        | spanStartLine site /= spanEndLine site && opensLayout options (Text.takeWhile (/= '\n') original) = indent (spanStartColumn site - 1)
        | otherwise = ""
    after
        | opensLayout options suffix = indent (spanEndColumn site - 1 - Text.length closing)
        | otherwise = ""
    indent width = lineEnding <> Text.replicate width " "
    lineEnding :: Text.Text
    lineEnding
        | "\r\n" `Text.isInfixOf` original || "\r" `Text.isSuffixOf` suffix = "\r\n"
        | otherwise = "\n"
    identifier ch = isAlphaNum ch || ch == '_' || ch == '\''

{- | The node that replaces a use of an identifier.
A use of a variant's original method with a real source span is a candidate, and the plugin records its decision about it.
The switch of an accepted candidate replaces its node.
-}
visitOccurrence :: Inspection -> Set String -> Occurrence -> TcM (LHsExpr GhcTc)
visitOccurrence inspection spellings occurrence
    | Just variants <- Map.lookup (occurrenceName occurrence) (inspectionVariants inspection)
    , RealSrcSpan site buffered <- occurrenceNameSpan occurrence = do
        let file = Text.pack (unpackFS (srcSpanFile site))
        own <- inOwnFile inspection (Text.unpack (sourceFileAt (inspectionLexedSource inspection) file (srcSpanStartLine site)))
        let facts resolved =
                CandidateFacts
                    { candidateFactVariant = resolvedDecision resolved
                    , candidateStartLine = srcSpanStartLine site
                    , candidateStartColumn = srcSpanStartCol site
                    , candidateEndLine = srcSpanEndLine site
                    , candidateEndColumn = srcSpanEndCol site
                    , candidateFile = file
                    , candidateInOwnFile = own
                    , candidateBooleanFixityConflict = occurrenceBooleanFixityConflict occurrence
                    , candidateRightSectionOperator = occurrenceRightSectionOperator occurrence
                    , candidateLexicalNegation = inspectionLexicalNegation inspection
                    , candidateLexedSource = inspectionLexedSource inspection
                    , candidateBufferSpan = case buffered of
                        Strict.Just span' -> Just (bufPos (bufSpanStart span'), bufPos (bufSpanEnd span'))
                        Strict.Nothing -> Nothing
                    , candidateParserOptions = initParserOpts (inspectionFlags inspection)
                    , candidateReplacementEntities = resolvedReplacementEntities resolved
                    , candidateReplacementBound = Set.member (Text.unpack (replacementText (resolvedDecision resolved))) spellings
                    , candidateBoundaryOperand = if usesComparisonOperand (renderOperatorId (resolvedOperator resolved)) then boundaryOperand occurrence else Nothing
                    , candidateDeclarations = occurrenceDeclarations occurrence
                    }
        alternatives <- traverse (\resolved -> check resolved (facts resolved)) variants
        pure $! switchOccurrence occurrence (catMaybes alternatives)
    | otherwise = pure (occurrenceNode occurrence)
  where
    check :: ResolvedVariant -> CandidateFacts -> TcM (Maybe ((Id, Int), Id))
    check resolved facts = do
        decided <- orAbsorb (first (unrepresentable facts) (decideCandidate (resolvedOperator resolved) (sourceFilePath (mutableSourceFile (inspectionModule inspection))) (inspectionText inspection) facts))
        (decision, alternative) <- case decided of
            Reject _ -> pure (decided, Nothing)
            Switch key _ _ -> do
                verified <- liftIO (replayed (confirmsReplacement (inspectionLexedSource inspection) (inspectionCompiler inspection) (inspectionFlags inspection) (candidateFile facts) (inspectionText inspection) (keySpan key) (keyOriginal key) (keyReplacement key)))
                case verified of
                    Right True -> do
                        let name = resolvedReplacement resolved
                        replacement <- if isDataOcc (getOccName name) then dataConWorkId <$> tcLookupDataCon name else tcLookupId name
                        rejection <- validation replacement occurrence
                        case rejection of
                            Just (reason, detail) -> pure (rejectedWith reason detail key, Nothing)
                            Nothing -> do
                                guard <- guardOf inspection (mutantIdOf key)
                                pure (decided, Just (guard, replacement))
                    Right False -> pure (rejectedWith SpanTextMismatch "preprocessed replacement" key, Nothing)
                    Left exception -> pure (rejectedWith ValidationException (raised "preprocessing the replacement" exception) key, Nothing)
        updTcRef (inspectionDecisions inspection) (decision :)
        pure alternative

    rejectedWith :: RejectionReason -> String -> MutantKey -> CandidateDecision
    rejectedWith reason detail key = Reject (RejectedCandidate (keyOperator key) (keyVariant key) (keySpan key) (keyOriginal key) (Just (keyReplacement key)) reason (Text.pack detail))

    unrepresentable :: CandidateFacts -> SpanRejection -> InspectionFailure
    unrepresentable facts = UnrepresentableSpan (candidateFile facts) (candidateStartLine facts) (candidateStartColumn facts) (candidateEndLine facts) (candidateEndColumn facts)

{- | Whether the replay of an edit through the module's preprocessors confirms the replacement, or the exception that the replay raised.
A preprocessor that runs and exits with a failure refuses the edited source, so that replay doesn't confirm the replacement.
GHC reports such an exit as a 'ProgramError' whose text gives the exit code.
Every other exception stays an exception, such as the one of a preprocessor that doesn't start.
-}
replayed :: IO Bool -> IO (Either SomeException Bool)
replayed replay = refusal <$> tryJust synchronous replay
  where
    refusal (Left exception) | Just (ProgramError text) <- fromException exception, "(Exit code: " `isInfixOf` text = Right False
    refusal outcome = outcome

-- | The detail of a candidate whose validation raised this exception in this step, which names the step and gives the exception's own text.
raised :: String -> SomeException -> String
raised step (SomeException exception) = step <> " raised an exception: " <> displayException exception

{- | The reason why validation rejects the switch of the occurrence to this replacement, or nothing when the switch passes.
The plugin desugars the original use and the replacement's use alone, each inside the occurrence's wrappers.
A desugaring that fails or reports an error gives @desugar-diagnostic@.
When both succeed, Core Lint runs with the fragment's free variables in scope and without the check of fixed representation.
It checks the replacement only when the original passes.
A Lint that fails gives @core-lint@, and two Core types that differ give @type-mismatch@.
Validation catches the synchronous exceptions of its own steps, and an asynchronous exception passes through.
A step that throws gives @validation-exception@ with a detail that names the step and gives the exception's text.
-}
validation :: Id -> Occurrence -> TcM (Maybe (RejectionReason, String))
validation _ occurrence
    | occurrencePatternInput occurrence && isDataOcc (getOccName (occurrenceName occurrence)) = pure (Just (PatternMatchCoverage, ""))
validation replacement occurrence = validateExpressions (occurrenceNode occurrence) (L (getLoc (occurrenceNode occurrence)) (replacementUse replacement occurrence))

validateExpressions :: LHsExpr GhcTc -> LHsExpr GhcTc -> TcM (Maybe (RejectionReason, String))
validateExpressions originalNode replacementNode = do
    original <- desugared "desugaring the original" originalNode
    patched <- desugared "desugaring the replacement" replacementNode
    flags <- getDynFlags
    case (,) <$> original <*> patched of
        Right (originalCore, patchedCore) -> do
            linted <- liftIO (tryJust synchronous (evaluate (all (passesLint flags) [originalCore, patchedCore])))
            compared <- liftIO (tryJust synchronous (evaluate (exprType originalCore `eqType` exprType patchedCore)))
            pure $ case (linted, compared) of
                (Left exception, _) -> Just (ValidationException, raised "linting the Core" exception)
                (Right False, _) -> Just (CoreLint, "")
                (Right True, Left exception) -> Just (ValidationException, raised "comparing the Core types" exception)
                (Right True, Right False) -> Just (TypeMismatch, "")
                (Right True, Right True) -> Nothing
        Left rejection -> pure (Just rejection)
  where
    desugared :: String -> LHsExpr GhcTc -> TcM (Either (RejectionReason, String) CoreExpr)
    desugared step expression = do
        environment <- getEnv
        attempt <- liftIO (tryJust synchronous (runIOEnv environment (initDsTc (dsLExpr expression))))
        pure $ case attempt of
            Right (messages, Just core) | null (getErrorMessages messages) -> Right core
            Right _ -> Left (DesugarDiagnostic, "")
            Left exception -> Left (ValidationException, raised step exception)

    passesLint :: DynFlags -> CoreExpr -> Bool
    passesLint flags core = isNothing (lintExpr (lintConfig flags core) core)

    lintConfig :: DynFlags -> CoreExpr -> LintConfig
    lintConfig flags core =
        let base = initLintConfig flags (exprFreeVarsList core)
         in base{l_flags = (l_flags base){lf_check_fixed_rep = False}}

{- | Match the input that GHC parsed with the written source or the output of its preprocessing phases.
GHC leaves the leading byte order mark out of the buffer when it reads the source.
-}
lexedSource :: ByteString -> ModSummary -> SourceBuffer
lexedSource bytes summary = sourceBuffer (ml_hs_file (ms_location summary)) (xopt Cpp flags) unmarked (if gopt Opt_Pp flags then Nothing else contents <$> ms_hspp_buf summary)
  where
    flags = ms_hspp_opts summary
    contents buffer = Text.pack (lexemeToString buffer (len buffer - cur buffer))
    unmarked :: Text.Text
    unmarked = let decoded = decodeUtf8Lenient bytes in fromMaybe decoded (Text.stripPrefix (Text.singleton '\xFEFF') decoded)

type PatternBindings :: Type
type PatternBindings = Map (RealSrcSpan, Strict.Maybe BufSpan) [String]

-- | GHC erases required type patterns, so the span that identifies an equation's patterns in both modules keys their binders.
renamedPatternBindings :: HsGroup GhcRn -> PatternBindings
renamedPatternBindings = Map.fromListWith (<>) . collect
  where
    collect :: (Data node) => node -> [((RealSrcSpan, Strict.Maybe BufSpan), [String])]
    collect node = bindings <> concat (gmapQ collect node)
      where
        bindings = case equationPatterns <$> (cast node :: Maybe (LMatch GhcRn (LHsExpr GhcRn))) of
            Just (RealSrcSpan site buffer, patterns) -> [((site, buffer), concatMap localTermName (collectPatsBinders CollNoDictBinders patterns))]
            _ -> []

localTermName :: Name -> [String]
localTermName name = [occNameString (getOccName name) | isInternalName name, isVarName name]

{- | The spellings of the local term variables in a top-level declaration.
The declaration itself binds every local variable that it uses, so the set holds the spelling of every variable that the declaration binds.
A use of an entity that a module defines, such as a record field named in a pattern, binds nothing, so it adds no spelling.
The query walks every node of the declaration, also the forms that the rewrite doesn't enter, such as a pattern guard.
It also finds the variable that a record wildcard binds, which has no text in the declaration.
-}
declarationSpellings :: PatternBindings -> LHsBind GhcTc -> Set String
declarationSpellings renamed = Set.fromList . spellingsIn
  where
    spellingsIn :: (Data node) => node -> [String]
    spellingsIn node = case cast node of
        Just variable -> localTermName (varName variable)
        Nothing -> patternNames <> concat (gmapQ spellingsIn node)
      where
        patternNames = case equationPatterns <$> (cast node :: Maybe (LMatch GhcTc (LHsExpr GhcTc))) of
            Just (RealSrcSpan site buffer, _) -> Map.findWithDefault [] (site, buffer) renamed
            _ -> []

{- | Resolve the written replacement in its expression namespace.
Variable lookup includes record selectors when the module exposes them as functions.
-}
scopedEntities :: TcGblEnv -> Name -> Maybe ModuleName -> [ScopedEntity]
scopedEntities env replacement qualifier =
    [ ScopedEntity (greName element == replacement) (maybe Text.empty (Text.pack . moduleNameString . moduleName) (nameModule_maybe (greName element)))
    | element <- lookupGRE (tcg_rdr_env env) (LookupRdrName (maybe mkRdrUnqual mkRdrQual qualifier occurrence) which)
    ]
  where
    occurrence = getOccName replacement
    which :: WhichGREs GREInfo
    which
        | isDataOcc occurrence = SameNameSpace
        | otherwise = RelevantGREs{includeFieldSelectors = WantNormal, lookupVariablesForFields = False, lookupTyConsAsWell = False}

-- | The guard of the mutant with this id, which the plugin creates the first time that it switches the mutant.
guardOf :: Inspection -> MutantId -> TcM (Id, Int)
guardOf inspection mutant = do
    known <- readTcRef (inspectionGuards inspection)
    installed <- case Map.lookup mutant known of
        Just (guard, count) -> pure (guard, count + 1)
        Nothing -> do
            guard <- newGuard (inspectionOwner inspection) mutant
            updTcRef (inspectionGuardNames inspection) (Map.insert (varName guard) mutant)
            pure (guard, 1)
    updTcRef (inspectionGuards inspection) (Map.insert mutant installed)
    pure installed

{- | Whether the path that a span holds names the module's own source file.
The plugin resolves each such path once, the same way as the module's source path.
-}
inOwnFile :: Inspection -> FilePath -> TcM Bool
inOwnFile inspection file = do
    known <- readTcRef (inspectionFiles inspection)
    case Map.lookup file known of
        Just own -> pure own
        Nothing -> do
            own <- liftIO ((== Just (mutableFile (inspectionModule inspection))) <$> sourcePath file)
            updTcRef (inspectionFiles inspection) (Map.insert file own)
            pure own

-- | The value, or the failure that the inspection of the module raises.
orAbsorb :: Either InspectionFailure a -> TcM a
orAbsorb = either (liftIO . throwIO) pure

-- | The bytes of the source file at this canonical path.
readSource :: AbsolutePath -> IO ByteString
readSource file = either (throwIO . UnreadableSource file) pure =<< try (ByteString.readFile (Text.unpack (renderAbsolutePath file)))

{- | The result of the action, or the failure that it raised or reported.
Every synchronous exception and every error that the action reports to the type checker is such a failure, and the action's errors never reach the module's own messages.
Asynchronous exceptions pass through.
-}
absorbing :: TcM a -> TcM (Either InspectionFailure a)
absorbing action = do
    environment <- getEnv
    attempt <- liftIO (tryJust synchronous (runIOEnv environment (tryTc action)))
    pure $ case attempt of
        Left exception -> Left (fromMaybe (UnexpectedException exception) (fromException exception))
        Right (Nothing, messages) -> Left (TypecheckerErrors (renderedErrors messages))
        Right (Just value, messages)
            | null (getErrorMessages messages) -> Right value
            | otherwise -> Left (TypecheckerErrors (renderedErrors messages))

-- | The exception when it's synchronous, and nothing for an asynchronous one, which passes through.
synchronous :: SomeException -> Maybe SomeException
synchronous exception
    | isJust (fromException @SomeAsyncException exception) = Nothing
    | otherwise = Just exception

renderedErrors :: Messages TcRnMessage -> [String]
renderedErrors = map (renderWithContext defaultSDocContext) . pprMsgEnvelopeBagWithLocDefault . getErrorMessages

-- | The instructions in the session file that the plugin's option names.
readInstructions :: [CommandLineOption] -> IO Instructions
readInstructions options = do
    path <- orStop (sessionFileOption options)
    bytes <- orStop . first (UnreadableSession path) =<< try (ByteString.readFile path)
    orStop (instructionsFromFile path bytes)

moduleFacts :: ModSummary -> IO ModuleFacts
moduleFacts summary = do
    source <- maybe (pure Nothing) sourcePath (ml_hs_file (ms_location summary))
    pure
        ModuleFacts
            { factUnit = Text.pack (unitIdString (ms_unitid summary))
            , factModule = Text.pack (moduleNameString (ms_mod_name summary))
            , factSource = source
            , factSourceHash = fingerprintDigest (ms_hs_hash summary)
            }

-- | The canonical path of a source file that GHC names relative to its working directory or absolutely: the real path, with every symbolic link resolved.
sourcePath :: FilePath -> IO (Maybe AbsolutePath)
sourcePath file = parseAbsolutePath . Text.pack <$> canonicalizePath file

-- | Writes the manifest's bytes at this path, or stops the compilation when that fails.
writeManifest :: FilePath -> ByteString -> IO ()
writeManifest path bytes = orStop . first (UnwritableManifest path) =<< try (writeAtomically path bytes)

{- | Replaces the file at the path with the bytes, and first creates the directory of the path when it doesn't exist.
The bytes go to a temporary file in the same directory, which a rename then moves to the path, and a failed write removes the temporary file.
-}
writeAtomically :: FilePath -> ByteString -> IO ()
writeAtomically path bytes = do
    createDirectoryIfMissing True directory
    bracketOnError (openBinaryTempFileWithDefaultPermissions directory (takeFileName path <> ".tmp")) discard $ \(temporary, handle) -> do
        ByteString.hPut handle bytes
        hClose handle
        renameFile temporary path
  where
    directory :: FilePath
    directory = takeDirectory path

    discard :: (FilePath, Handle) -> IO ()
    discard (temporary, handle) = hClose handle *> removeFile temporary

-- | The value, or the error without a source location that stops the compilation of the module.
orStop :: Either PluginFailure a -> IO a
orStop = either (throwGhcExceptionIO . ProgramError . renderPluginFailure) pure
