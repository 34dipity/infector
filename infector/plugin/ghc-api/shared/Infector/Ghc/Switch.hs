{- | Everything that the plugin adds to a module: the switch at each mutated use, a guard for each mutant, and the module's one probe.
The added code refers only to entities of the package @ghc-internal@, so a module needs no new dependency.
-}
module Infector.Ghc.Switch (
    switchOccurrence,
    switchCondition,
    switchPosition,
    negateCondition,
    replacementUse,
    newGuard,
    guardBindings,
) where

import Control.Exception (evaluate, throwIO)
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Foldable (for_)
import Data.Kind qualified as Kind
import Data.List (stripPrefix)
import Data.Text qualified as Text
import GHC.Builtin.Names (ioTyConName, unpackCStringName)
import GHC.Builtin.Types (boolTy, charTy, consDataCon, falseDataConId, justDataCon, manyDataConTy, maybeTyCon, nilDataCon, nothingDataCon, stringTy, trueDataConId, unitDataConId, unitTy)
import GHC.Builtin.Types.Prim (addrPrimTy)
import GHC.Core (Alt (Alt), AltCon (DEFAULT, DataAlt), Bind (NonRec), CoreExpr, Expr (Lit, Type, Var))
import GHC.Core.DataCon (dataConOrigResTy)
import GHC.Core.FVs (exprFreeVarsList)
import GHC.Core.Lint (lintExpr)
import GHC.Core.Make (mkCharExpr, mkConsExpr, mkCoreApps, mkCoreLams, mkCoreLet, mkIfThenElse, mkJustExpr, mkNilExpr, mkNothingExpr, mkStringExpr, mkWildCase)
import GHC.Core.Seq (seqExpr)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCon (TyCon)
import GHC.Core.Type (Type, funArgTy, mkTyConApp, mkVisFunTyMany, unrestricted)
import GHC.Core.Utils (exprType)
import GHC.Data.Bag (bagToList, unitBag)
import GHC.Data.FastString (fsLit, unpackFS)
import GHC.Driver.Config.Core.Lint (initLintConfig)
import GHC.Driver.DynFlags (getDynFlags)
import GHC.Hs (GhcTc, HsBindLR (VarBind), HsExpr (HsApp, HsIf, HsPar, HsVar), LHsBind, LHsExpr)
import GHC.Hs.Utils (mkHsWrap)
import GHC.Iface.Env (lookupOrig, newGlobalBinder)
import GHC.Parser.Annotation (HasAnnotation, noAnnSrcSpan)
import GHC.Tc.Types (TcM)
import GHC.Tc.Types.Evidence (EvTerm (EvExpr), HsWrapper (WpLet, WpTyApp), TcEvBinds (EvBinds), mkGivenEvBind)
import GHC.Tc.Utils.Env (tcLookupDataCon, tcLookupId, tcLookupTyCon)
import GHC.Tc.Utils.Monad (newSysLocalId)
import GHC.Types.Basic (neverInlinePragma)
import GHC.Types.Id (idType, mkLocalId, setInlinePragma)
import GHC.Types.Literal (mkLitString)
import GHC.Types.Name (getOccString)
import GHC.Types.Name.Occurrence (mkDataOcc, mkVarOcc)
import GHC.Types.SrcLoc (GenLocated (L), SrcSpan (UnhelpfulSpan), UnhelpfulSpanReason (UnhelpfulOther), generatedSrcSpan, getLoc, mkGeneralSrcSpan, unLoc)
import GHC.Types.Var (Id)
import GHC.Unit.Types (Module, ghcInternalUnit, mkModule)
import GHC.Utils.Outputable (SDoc, defaultSDocContext, ppr, renderWithContext, vcat)
import Infector.Ghc.Ast (Occurrence (occurrenceNode, occurrenceWrapper))
import Infector.Ghc.ModuleAction (InspectionFailure (IllTypedBinding, MistypedBinding))
import Infector.Ghc.Syntax (wrapExpression)
import Infector.Protocol.MutantIdentity (MutantId, renderMutantId)
import Language.Haskell.Syntax.Extension (noExtField)
import Language.Haskell.Syntax.Module.Name (mkModuleName)
import Text.Read (readMaybe)

{- | Select the active replacement at the function head and use the original when all guards are false.
Each replacement keeps the original use's wrappers of type and dictionary arguments.
The original has a generated parenthesis so the guards add no coverage ticks.
-}
switchOccurrence :: Occurrence -> [((Id, Int), Id)] -> LHsExpr GhcTc
switchOccurrence occurrence [] = occurrenceNode occurrence
switchOccurrence occurrence alternatives =
    L (getLoc original) (HsPar noExtField (foldr branch (generated (HsPar noExtField original)) alternatives))
  where
    original :: LHsExpr GhcTc
    original = occurrenceNode occurrence

    branch :: ((Id, Int), Id) -> LHsExpr GhcTc -> LHsExpr GhcTc
    branch (guard, replacement) fallback =
        generated (HsIf noExtField (numberedGuard guard) (generated (replacementUse replacement occurrence)) fallback)

-- | Apply the selected Boolean function to one copy of the condition.
switchCondition :: (Id, Int) -> Id -> Id -> LHsExpr GhcTc -> LHsExpr GhcTc
switchCondition guard negation identity condition =
    L (getLoc condition) (HsApp noExtField selected (generated (unLoc condition)))
  where
    selected :: LHsExpr GhcTc
    selected = generated (HsIf noExtField (numberedGuard guard) (variable negation) (generated (mkHsWrap (WpTyApp boolTy) (unLoc (variable identity)))))
    variable :: Id -> LHsExpr GhcTc
    variable identifier = generated (HsVar noExtField (generated identifier))

numberedGuard :: (Id, Int) -> LHsExpr GhcTc
numberedGuard (identifier, position) =
    generated (HsVar noExtField (L (noAnnSrcSpan (mkGeneralSrcSpan (fsLit (positionPrefix <> show position)))) identifier))

positionPrefix :: String
positionPrefix = "infector switch "

-- | Read the insertion number from the generated guard reference.
switchPosition :: SrcSpan -> Maybe Int
switchPosition (UnhelpfulSpan (UnhelpfulOther label)) = stripPrefix positionPrefix (unpackFS label) >>= readMaybe
switchPosition _ = Nothing

negateCondition :: Id -> LHsExpr GhcTc -> LHsExpr GhcTc
negateCondition negation condition = generated (HsApp noExtField (generated (HsVar noExtField (generated negation))) condition)

-- | The use of the replacement in place of the original use, inside the original use's wrappers of type and dictionary arguments.
replacementUse :: Id -> Occurrence -> HsExpr GhcTc
replacementUse replacement occurrence = mkHsWrap (occurrenceWrapper occurrence) (HsVar noExtField (generated replacement))

-- | A new top-level binder of type @Bool@ that GHC never inlines, named after the mutant's id.
newGuard :: Module -> MutantId -> TcM Id
newGuard owner mutant = do
    name <- newGlobalBinder owner (mkVarOcc ("$infector_g_" <> Text.unpack (renderMutantId mutant))) generatedSrcSpan
    pure $! mkLocalId name manyDataConTy boolTy `setInlinePragma` neverInlinePragma

{- | The top-level bindings of the module's probe and of each guard, which applies the probe to its mutant's id.
The probe of an id gives @True@ exactly when @INFECTOR_ACTIVE@ holds that id.
It evaluates the Core of every binding before it returns the bindings.
-}
guardBindings :: Module -> [(MutantId, Id)] -> TcM [LHsBind GhcTc]
guardBindings owner guards = do
    internals <- lookupInternals
    probeName <- newGlobalBinder owner (mkVarOcc "$infector_probe") generatedSrcSpan
    let probe = mkLocalId probeName manyDataConTy (mkVisFunTyMany addrPrimTy boolTy) `setInlinePragma` neverInlinePragma
        guardBinding :: (MutantId, Id) -> TcM (LHsBind GhcTc)
        guardBinding (mutant, guard) = embedded guard (apply probe [Lit (mkLitString (Text.unpack (renderMutantId mutant)))])
    probeBinding <- embedded probe =<< probeExpression internals
    (probeBinding :) <$> traverse guardBinding guards

-- | The entities of @ghc-internal@ that the probe and the guards use.
type Internals :: Kind.Type
data Internals = Internals
    { internalLookupEnv :: Id
    , internalUnsafePerformIO :: Id
    , internalWriteMarker :: CoreExpr
    , internalBindIO :: Id
    , internalThenIO :: Id
    , internalReturnIO :: Id
    , internalEqString :: Id
    , internalAppend :: Id
    , internalIO :: TyCon
    }

lookupInternals :: TcM Internals
lookupInternals = do
    lookupEnv <- internal "GHC.Internal.System.Environment" "lookupEnv"
    unsafePerformIO <- internal "GHC.Internal.IO.Unsafe" "unsafePerformIO"
    bindIO <- internal "GHC.Internal.Base" "bindIO"
    thenIO <- internal "GHC.Internal.Base" "thenIO"
    returnIO <- internal "GHC.Internal.Base" "returnIO"
    eqString <- internal "GHC.Internal.Base" "eqString"
    append <- internal "GHC.Internal.Base" "++"
    writeMarker <- traceMarkerWriter bindIO returnIO append
    io <- tcLookupTyCon ioTyConName
    pure
        Internals
            { internalLookupEnv = lookupEnv
            , internalUnsafePerformIO = unsafePerformIO
            , internalWriteMarker = writeMarker
            , internalBindIO = bindIO
            , internalThenIO = thenIO
            , internalReturnIO = returnIO
            , internalEqString = eqString
            , internalAppend = append
            , internalIO = io
            }

-- | A concurrent writer can hold the regular marker for an id shared by two compiled guards.
traceMarkerWriter :: Id -> Id -> Id -> TcM CoreExpr
traceMarkerWriter bindIO returnIO append = do
    writeFileId <- internal "GHC.Internal.System.IO" "writeFile"
    catchJust <- internal "GHC.Internal.Control.Exception.Base" "catchJust"
    busy <- internal "GHC.Internal.System.IO.Error" "isAlreadyInUseError"
    exceptionInstance <- internal "GHC.Internal.IO.Exception" "$fExceptionIOException"
    fileType <- internal "GHC.Internal.System.Posix.Internals" "fileType"
    regular <- tcLookupDataCon =<< lookupOrig (mkModule ghcInternalUnit (mkModuleName "GHC.Internal.IO.Device")) (mkDataOcc "RegularFile")
    failIO <- internal "GHC.Internal.Base" "failIO"
    message <- mkStringExpr "expected a regular trace marker at "
    path <- newSysLocalId (fsLit "marker") manyDataConTy stringTy
    exception <- newSysLocalId (fsLit "exception") manyDataConTy (funArgTy (idType busy))
    ignored <- newSysLocalId (fsLit "busy") manyDataConTy unitTy
    kind <- newSysLocalId (fsLit "fileType") manyDataConTy (dataConOrigResTy regular)
    let done = apply returnIO [Type unitTy, Var unitDataConId]
        invalid = apply failIO [Type unitTy, apply append [Type charTy, message, Var path]]
        verified = mkWildCase (Var kind) (unrestricted (idType kind)) (exprType done) [Alt DEFAULT [] invalid, Alt (DataAlt regular) [] done]
        verify = apply bindIO [Type (idType kind), Type unitTy, apply fileType [Var path], mkCoreLams [kind] verified]
        select = mkCoreLams [exception] (mkIfThenElse (apply busy [Var exception]) (mkJustExpr unitTy (Var unitDataConId)) (mkNothingExpr unitTy))
        write = apply writeFileId [Var path, mkNilExpr charTy]
    pure (mkCoreLams [path] (apply catchJust [Type (idType exception), Type unitTy, Type unitTy, Var exceptionInstance, select, write, mkCoreLams [ignored] verify]))

{- | The probe of type @Addr# -> Bool@ decodes a hexadecimal id and gives @True@ exactly when @INFECTOR_ACTIVE@ holds that id.
An empty @INFECTOR_ACTIVE@ or @INFECTOR_TRACE@ counts as an absent one.
When @INFECTOR_TRACE@ names a directory, the probe creates the empty file named after the id in that directory before it returns.
It creates the file when no mutant is active or when the id is the active one, which leaves the active mutant's witness alone.
A concurrent writer can supply the same marker.
Other failures raise from the probe.
-}
probeExpression :: Internals -> TcM CoreExpr
probeExpression internals = do
    address <- newSysLocalId (fsLit "address") manyDataConTy addrPrimTy
    unpack <- tcLookupId unpackCStringName
    mutant <- newSysLocalId (fsLit "mutant") manyDataConTy stringTy
    active <- newSysLocalId (fsLit "active") manyDataConTy maybeString
    trace <- newSysLocalId (fsLit "trace") manyDataConTy maybeString
    hit <- newSysLocalId (fsLit "hit") manyDataConTy boolTy
    record <- newSysLocalId (fsLit "record") manyDataConTy boolTy
    activeName <- mkStringExpr "INFECTOR_ACTIVE"
    traceName <- mkStringExpr "INFECTOR_TRACE"
    hitBody <- matchNonEmpty active boolTy (Var falseDataConId) (\value -> apply (internalEqString internals) [Var value, Var mutant])
    recordBody <- matchNonEmpty active boolTy (Var trueDataConId) (const (Var hit))
    let answer :: CoreExpr
        answer = apply (internalReturnIO internals) [Type boolTy, Var hit]

        created :: Id -> CoreExpr
        created directory =
            apply
                (internalThenIO internals)
                [ Type unitTy
                , Type boolTy
                , mkCoreApps (internalWriteMarker internals) [apply (internalAppend internals) [Type charTy, Var directory, mkConsExpr charTy (mkCharExpr '/') (Var mutant)]]
                , answer
                ]

        lookedUp :: CoreExpr -> Id -> CoreExpr -> CoreExpr
        lookedUp name variable continuation = apply (internalBindIO internals) [Type maybeString, Type boolTy, apply (internalLookupEnv internals) [name], mkCoreLams [variable] continuation]
    traced <- matchNonEmpty trace (mkTyConApp (internalIO internals) [boolTy]) answer (\directory -> mkIfThenElse (Var record) (created directory) answer)
    let action = lookedUp activeName active (lookedUp traceName trace (mkCoreLet (NonRec hit hitBody) (mkCoreLet (NonRec record recordBody) traced)))
        decoded = NonRec mutant (apply unpack [Var address])
    pure (mkCoreLams [address] (mkCoreLet decoded (apply (internalUnsafePerformIO internals) [Type boolTy, action])))

{- | The Core that matches a variable that holds what @lookupEnv@ gave and that gives a value of this type.
It gives the first expression for @Nothing@ and the function's expression for the string of @Just@.
-}
matchValue :: Id -> Type -> CoreExpr -> (Id -> CoreExpr) -> TcM CoreExpr
matchValue variable result absent present = do
    value <- newSysLocalId (fsLit "value") manyDataConTy stringTy
    pure (mkWildCase (Var variable) (unrestricted maybeString) result [Alt (DataAlt nothingDataCon) [] absent, Alt (DataAlt justDataCon) [value] (present value)])

-- | Like 'matchValue', but an empty string gives the first expression too, so an empty value counts as an absent variable.
matchNonEmpty :: Id -> Type -> CoreExpr -> (Id -> CoreExpr) -> TcM CoreExpr
matchNonEmpty variable result absent present = do
    first <- newSysLocalId (fsLit "first") manyDataConTy charTy
    rest <- newSysLocalId (fsLit "rest") manyDataConTy stringTy
    matchValue variable result absent $ \value ->
        mkWildCase (Var value) (unrestricted stringTy) result [Alt (DataAlt nilDataCon) [] absent, Alt (DataAlt consDataCon) [first, rest] (present value)]

-- | The function applied to the arguments.
apply :: Id -> [CoreExpr] -> CoreExpr
apply function = mkCoreApps (Var function)

-- | What @lookupEnv@ gives for an environment variable: its value, or nothing when the variable is absent.
maybeString :: Type
maybeString = mkTyConApp maybeTyCon [stringTy]

{- | A top-level binding of the binder to the Core expression, embedded in the typechecked syntax tree as the right-hand side of an evidence binding.
It evaluates the expression and runs Core Lint on it once before it returns the binding.
The expression is Core that the plugin built by hand, which no type checker has seen, so a Lint error raises 'IllTypedBinding'.
Lint accepts consistent Core of any type, so an expression whose type differs from the binder's type raises 'MistypedBinding'.
-}
embedded :: Id -> CoreExpr -> TcM (LHsBind GhcTc)
embedded binder core = do
    liftIO (evaluate (seqExpr core))
    flags <- getDynFlags
    for_ (lintExpr (initLintConfig flags (exprFreeVarsList core)) core) $ \errors ->
        liftIO (throwIO (IllTypedBinding (getOccString binder) (rendered (vcat (bagToList errors)))))
    unless (exprType core `eqType` idType binder) $
        liftIO (throwIO (MistypedBinding (getOccString binder) (rendered (ppr (exprType core))) (rendered (ppr (idType binder)))))
    evidence <- newSysLocalId (fsLit "infector_rhs") manyDataConTy (idType binder)
    let body :: HsExpr GhcTc
        body = wrapExpression (WpLet (EvBinds (unitBag (mkGivenEvBind evidence (EvExpr core))))) (HsVar noExtField (generated evidence))
    pure $! generated (VarBind noExtField binder (generated body))
  where
    rendered :: SDoc -> String
    rendered = renderWithContext defaultSDocContext

-- | The entity with this name in this module of @ghc-internal@.
internal :: String -> String -> TcM Id
internal moduleName name = tcLookupId =<< lookupOrig (mkModule ghcInternalUnit (mkModuleName moduleName)) (mkVarOcc name)

-- | The value at a generated span, which no source position names.
generated :: (HasAnnotation l) => a -> GenLocated l a
generated = L (noAnnSrcSpan generatedSrcSpan)
