{- | The forms of an expression that the traversal distinguishes, with the same names for every supported GHC series.
Each series reads its expressions into these forms with a case that names every constructor of GHC's syntax tree.
-}
module Infector.Ghc.ExpressionForm (
    TypedForm (..),
    RenamedForm (..),
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import GHC.Hs (
    ArithSeqInfo,
    ExprLStmt,
    GhcRn,
    GhcTc,
    HsDoFlavour,
    HsLamVariant,
    HsLocalBinds,
    HsRecordBinds,
    HsTupArg,
    LGRHS,
    LHsExpr,
    LHsSigWcType,
    LHsWcType,
    MatchGroup,
    SyntaxExpr,
    XXExprGhcTc,
 )
import GHC.Types.Basic (Boxity)
import GHC.Types.Fixity (Fixity)
import GHC.Types.Var (Id)
import Language.Haskell.Syntax.Extension (
    NoGhcTc,
    XApp,
    XAppTypeE,
    XArithSeq,
    XCase,
    XDo,
    XExplicitList,
    XExplicitTuple,
    XExprWithTySig,
    XIf,
    XLam,
    XLet,
    XMultiIf,
    XPar,
    XRec,
    XRecordCon,
 )
import Language.Haskell.Syntax.Pat (ConLikeP)

-- | A typechecked expression by the form that decides how the traversal treats it, with the fields of GHC's constructor.
type TypedForm :: Type
data TypedForm
    = -- | A form that the traversal never enters, such as a literal, a hole, or a splice.
      Inert
    | Variable Id
    | Lambda (XLam GhcTc) HsLamVariant (MatchGroup GhcTc (LHsExpr GhcTc))
    | Application (XApp GhcTc) (LHsExpr GhcTc) (LHsExpr GhcTc)
    | TypeApplication (XAppTypeE GhcTc) (LHsExpr GhcTc) (LHsWcType (NoGhcTc GhcTc))
    | Parenthesized (XPar GhcTc) (LHsExpr GhcTc)
    | Tuple (XExplicitTuple GhcTc) [HsTupArg GhcTc] Boxity
    | Case (XCase GhcTc) (LHsExpr GhcTc) (MatchGroup GhcTc (LHsExpr GhcTc))
    | Conditional (XIf GhcTc) (LHsExpr GhcTc) (LHsExpr GhcTc) (LHsExpr GhcTc)
    | MultiWayIf (XMultiIf GhcTc) (NonEmpty (LGRHS GhcTc (LHsExpr GhcTc)))
    | Let (XLet GhcTc) (HsLocalBinds GhcTc) (LHsExpr GhcTc)
    | Do (XDo GhcTc) HsDoFlavour (XRec GhcTc [ExprLStmt GhcTc])
    | List (XExplicitList GhcTc) [LHsExpr GhcTc]
    | RecordConstruction (XRecordCon GhcTc) (XRec GhcTc (ConLikeP GhcTc)) (HsRecordBinds GhcTc)
    | Signature (XExprWithTySig GhcTc) (LHsExpr GhcTc) (LHsSigWcType (NoGhcTc GhcTc))
    | Sequence (XArithSeq GhcTc) (Maybe (SyntaxExpr GhcTc)) (ArithSeqInfo GhcTc)
    | Extension XXExprGhcTc

-- | A renamed infix form with its operator and operands, or any other renamed expression, since the traversal enters only the expansions of infix forms.
type RenamedForm :: Type
data RenamedForm
    = InfixApplication Fixity (LHsExpr GhcRn) (LHsExpr GhcRn) (LHsExpr GhcRn)
    | LeftSection (LHsExpr GhcRn) (LHsExpr GhcRn)
    | RightSection (LHsExpr GhcRn) (LHsExpr GhcRn)
    | NotInfix
