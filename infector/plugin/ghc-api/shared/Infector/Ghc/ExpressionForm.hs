{-# LANGUAGE DerivingStrategies #-}

{- | The forms of an expression and of a statement that the traversal distinguishes, with the same names for every supported GHC series.
Each series reads its syntax into these forms with a case that names every constructor of GHC's syntax tree.
The declarations 'omission' and 'treatment' decide what the traversal does with a node of each shape, for every series at once.
-}
module Infector.Ghc.ExpressionForm (
    TypedForm (..),
    RenamedForm (..),
    StatementForm (..),
    ChildlessShape (..),
    EnclosingShape (..),
    Omission (..),
    Treatment (..),
    omission,
    treatment,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import GHC.Core.ConLike (ConLike)
import GHC.Core.TyCo.Rep (Scaled)
import GHC.Hs (
    ArithSeqInfo,
    ExprLStmt,
    GhcRn,
    GhcTc,
    HsDoFlavour,
    HsExpr,
    HsLamVariant,
    HsLocalBinds,
    HsRecordBinds,
    HsThingRn,
    HsTupArg,
    LGRHS,
    LHsExpr,
    LHsSigWcType,
    LHsWcType,
    LPat,
    MatchGroup,
    ParStmtBlock,
    StmtLR,
    SyntaxExpr,
 )
import GHC.Tc.Types.Evidence (HsWrapper)
import GHC.Tc.Utils.TcType (TcTyVar, TcType)
import GHC.Types.Basic (Boxity)
import GHC.Types.Fixity (Fixity)
import GHC.Types.Var (Id)
import Infector.Protocol.Manifest (SkipReason (ArrowNotation, StaticForm, TemplateQuote))
import Language.Haskell.Syntax.Extension (
    NoGhcTc,
    XApp,
    XAppTypeE,
    XArithSeq,
    XBindStmt,
    XBodyStmt,
    XCase,
    XDo,
    XExplicitList,
    XExplicitTuple,
    XExprWithTySig,
    XIf,
    XLam,
    XLastStmt,
    XLet,
    XLetStmt,
    XMultiIf,
    XPar,
    XParStmt,
    XRec,
    XRecordCon,
 )
import Language.Haskell.Syntax.Pat (ConLikeP)

-- | What a node is when its form holds no child, so the traversal can't enter it.
type ChildlessShape :: Type
data ChildlessShape
    = OverloadedLiteral
    | Literal
    | Hole
    | RecordSelector
    | TypedSplice
    | MultiWayIfWithoutAlternatives
    | UntypedQuote
    | ArrowProcedure
    | RecursiveStatement
    | ApplicativeStatement
    | ParallelStatementWithoutBlocks
    deriving stock (Bounded, Enum, Eq, Show)

-- | What a node is when its form holds one expression.
type EnclosingShape :: Type
data EnclosingShape = Tick | BinaryTick | UnboxedSum | Negation | Pragma | TypedQuote | StaticPointer
    deriving stock (Bounded, Enum, Eq, Show)

-- | How the traversal leaves a node as it stands.
type Omission :: Type
data Omission
    = -- | The traversal reports nothing.
      PassOver
    | -- | The traversal reports the region of the node with this reason.
      Skip SkipReason
    deriving stock (Eq, Show)

-- | What the traversal does with a node whose form holds one expression: it enters that expression, or it leaves the node as it stands.
type Treatment :: Type
data Treatment = Enter | Omit Omission
    deriving stock (Eq, Show)

-- | The omission of each shape without a child, which every supported GHC series shares.
omission :: ChildlessShape -> Omission
omission shape = case shape of
    OverloadedLiteral -> PassOver
    Literal -> PassOver
    Hole -> PassOver
    RecordSelector -> PassOver
    TypedSplice -> PassOver
    MultiWayIfWithoutAlternatives -> PassOver
    UntypedQuote -> Skip TemplateQuote
    ArrowProcedure -> Skip ArrowNotation
    RecursiveStatement -> PassOver
    ApplicativeStatement -> PassOver
    ParallelStatementWithoutBlocks -> PassOver

-- | The treatment of each shape around one expression, which every supported GHC series shares.
treatment :: EnclosingShape -> Treatment
treatment shape = case shape of
    Tick -> Omit PassOver
    BinaryTick -> Omit PassOver
    UnboxedSum -> Omit PassOver
    Negation -> Enter
    Pragma -> Enter
    TypedQuote -> Omit (Skip TemplateQuote)
    StaticPointer -> Omit (Skip StaticForm)

-- | A typechecked expression by the form that names what it is, with the fields of GHC's constructor.
type TypedForm :: Type
data TypedForm
    = Variable Id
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
    | -- | An expression with the type and evidence arguments and abstractions of a wrapper.
      Wrapped HsWrapper (HsExpr GhcTc)
    | -- | The expansion of a renamed form that the type checker replaced.
      Expansion HsThingRn (HsExpr GhcTc)
    | ConstructorUse ConLike [TcTyVar] [Scaled TcType]
    | -- | A form by its shape alone, which holds no expression for the traversal.
      Named ChildlessShape
    | -- | A form of this shape around one expression, with the form around a replacement of that expression.
      Around EnclosingShape (LHsExpr GhcTc) (LHsExpr GhcTc -> HsExpr GhcTc)

-- | A renamed infix form with its operator and operands, or any other renamed expression, since the traversal enters only the expansions of infix forms.
type RenamedForm :: Type
data RenamedForm
    = InfixApplication Fixity (LHsExpr GhcRn) (LHsExpr GhcRn) (LHsExpr GhcRn)
    | LeftSection (LHsExpr GhcRn) (LHsExpr GhcRn)
    | RightSection (LHsExpr GhcRn) (LHsExpr GhcRn)
    | NotInfix

-- | A typechecked statement of a guard or a comprehension by the form that names what it is, with the fields of GHC's constructor that the traversal reads.
type StatementForm :: Type
data StatementForm
    = -- | A statement by its shape alone, which holds no part for the traversal.
      NamedStatement ChildlessShape
    | LastStatement (XLastStmt GhcTc GhcTc (LHsExpr GhcTc)) (LHsExpr GhcTc) (Maybe Bool) (SyntaxExpr GhcTc)
    | BindStatement (XBindStmt GhcTc GhcTc (LHsExpr GhcTc)) (LPat GhcTc) (LHsExpr GhcTc)
    | BodyStatement (XBodyStmt GhcTc GhcTc (LHsExpr GhcTc)) (LHsExpr GhcTc) (SyntaxExpr GhcTc) (SyntaxExpr GhcTc)
    | LetStatement (XLetStmt GhcTc GhcTc (LHsExpr GhcTc)) (HsLocalBinds GhcTc)
    | ParallelStatement (XParStmt GhcTc GhcTc (LHsExpr GhcTc)) (NonEmpty (ParStmtBlock GhcTc GhcTc)) (HsExpr GhcTc) (SyntaxExpr GhcTc)
    | -- | A transform statement's qualifiers, its function, and its key, with the statement that replaces them and keeps its other fields.
      TransformStatement [ExprLStmt GhcTc] (LHsExpr GhcTc) (Maybe (LHsExpr GhcTc)) ([ExprLStmt GhcTc] -> LHsExpr GhcTc -> Maybe (LHsExpr GhcTc) -> StmtLR GhcTc GhcTc (LHsExpr GhcTc))
