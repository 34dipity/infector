-- | Select a signed literal once GHC has simplified both mutation alternatives to primitive arithmetic.
module Infector.Ghc.MutationOffsets (installMutationOffsets) where

import Data.Kind qualified as Kind
import Data.List (isPrefixOf)
import Data.Set qualified as Set
import GHC.Builtin.PrimOps (PrimOp (IntAddOp, IntSubOp, WordAddOp, WordSubOp))
import GHC.Builtin.Types (falseDataCon, intDataCon, manyDataConTy, trueDataCon, wordDataCon)
import GHC.Core (Alt (Alt), AltCon (DEFAULT, DataAlt), Bind (NonRec, Rec), CoreBind, CoreExpr, Expr (App, Case, Cast, Lam, Let, Lit, Tick, Var), bindersOfBinds)
import GHC.Core.DataCon (DataCon, dataConWorkId)
import GHC.Core.Make (mkIfThenElse)
import GHC.Core.Opt.Monad (CoreM)
import GHC.Core.Opt.Pipeline.Types (CoreToDo (CoreDoPasses, CoreDoPluginPass, CoreDoWorkerWrapper))
import GHC.Core.Utils (exprType)
import GHC.Data.FastString (fsLit)
import GHC.Driver.DynFlags (getDynFlags, targetPlatform, ways)
import GHC.Driver.Plugins (CorePlugin)
import GHC.Driver.Session (GeneralFlag (Opt_Hpc, Opt_InsertBreakpoints), gopt)
import GHC.Platform (Platform)
import GHC.Platform.Ways (Way (WayProf), hasWay)
import GHC.Types.Id (Id, isPrimOpId_maybe, mkSysLocalM)
import GHC.Types.Literal (LitNumType (LitNumInt, LitNumWord), Literal (LitNumber), mkLitIntWrap, mkLitWordWrap)
import GHC.Types.Name (getOccString, getSrcSpan)
import GHC.Types.SrcLoc (generatedSrcSpan)
import GHC.Unit.Module.ModGuts (ModGuts (mg_binds))

-- | Worker/wrapper follows the simplification of class methods into primops in optimized builds.
installMutationOffsets :: CorePlugin
installMutationOffsets _ passes = do
    flags <- getDynFlags
    pure $
        if hasWay (ways flags) WayProf || any (`gopt` flags) [Opt_Hpc, Opt_InsertBreakpoints]
            then passes
            else concatMap (insert (targetPlatform flags)) passes
  where
    insert platform (CoreDoPasses nested) = [CoreDoPasses (concatMap (insert platform) nested)]
    insert platform step@CoreDoWorkerWrapper = [CoreDoPluginPass "Select mutation offsets" (selectOffsets platform), step]
    insert _ step = [step]

selectOffsets :: Platform -> ModGuts -> CoreM ModGuts
selectOffsets platform guts
    | Set.null guards = pure guts
    | otherwise = do
        rewritten <- traverse binding bindings
        pure guts{mg_binds = rewritten}
  where
    bindings = mg_binds guts
    guards = Set.fromList [i | i <- bindersOfBinds bindings, getSrcSpan i == generatedSrcSpan, "$infector_g_" `isPrefixOf` getOccString i]

    binding :: CoreBind -> CoreM CoreBind
    binding (NonRec binder rhs) = NonRec binder <$> walk rhs
    binding (Rec group) = Rec <$> traverse (traverse walk) group

    walk :: CoreExpr -> CoreM CoreExpr
    walk node = case node of
        Case (Var gate) _ result [Alt (DataAlt f) [] baseline, Alt (DataAlt t) [] active]
            | f == falseDataCon
            , t == trueDataCon
            , Set.member gate guards
            , Just (Arm x con literal original rebuild) <- arithmetic baseline
            , Just (Arm y other value replacement _) <- arithmetic active
            , x == y
            , con == other
            , literal == value
            , Just changed <- oppositeOffset platform original replacement literal
            , changed /= literal -> do
                offset <- mkSysLocalM (fsLit "offset") manyDataConTy (exprType (Lit literal))
                let choice = mkIfThenElse (Var gate) (Lit changed) (Lit literal)
                pure (Case choice offset result [Alt DEFAULT [] (rebuild (Var offset))])
        App fn arg -> App <$> walk fn <*> walk arg
        Lam binder body -> Lam binder <$> walk body
        Let binds body -> Let <$> binding binds <*> walk body
        Case scrutinee binder ty alts -> Case <$> walk scrutinee <*> pure binder <*> pure ty <*> traverse alternative alts
        Cast body coercion -> (`Cast` coercion) <$> walk body
        Tick tick body -> Tick tick <$> walk body
        _ -> pure node
    alternative (Alt pat binders rhs) = Alt pat binders <$> walk rhs

type Arm :: Kind.Type
data Arm = Arm Id DataCon Literal PrimOp (CoreExpr -> CoreExpr)

arithmetic :: CoreExpr -> Maybe Arm
arithmetic (Case (Var x) binder ty [Alt (DataAlt con) [v] (App (Var box) (App (App (Var prim) (Var operand)) (Lit k)))])
    | operand == v
    , con == intDataCon || con == wordDataCon
    , box == dataConWorkId con
    , Just op <- isPrimOpId_maybe prim =
        Just (Arm x con k op rebuild)
  where
    rebuild offset = Case (Var x) binder ty [Alt (DataAlt con) [v] (App (Var box) (App (App (Var prim) (Var v)) offset))]
arithmetic _ = Nothing

oppositeOffset :: Platform -> PrimOp -> PrimOp -> Literal -> Maybe Literal
oppositeOffset platform original changed (LitNumber size n) = case (size, original, changed) of
    (LitNumInt, IntAddOp, IntSubOp) -> Just signed
    (LitNumInt, IntSubOp, IntAddOp) -> Just signed
    (LitNumWord, WordAddOp, WordSubOp) -> Just unsigned
    (LitNumWord, WordSubOp, WordAddOp) -> Just unsigned
    _ -> Nothing
  where
    signed = mkLitIntWrap platform (negate n)
    unsigned = mkLitWordWrap platform (negate n)
oppositeOffset _ _ _ _ = Nothing
