{-# LANGUAGE DerivingStrategies #-}

{- | The forms of an expression and of a statement that the traversal distinguishes, with the same names for every supported GHC series.
Each series reads its syntax into these forms with a case that names every constructor of GHC's syntax tree.
The declaration 'treatment' decides what the traversal does with a node of each 'Shape', for every series at once.
-}
module Infector.Ghc.ExpressionForm (
    TypedForm (..),
    RenamedForm (..),
    StatementForm (..),
    Shape (..),
    Treatment (..),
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

-- | What a node is, for each expression and each statement that the traversal has no case of its own for.
type Shape :: Type
data Shape
    = OverloadedLiteral
    | Literal
    | Hole
    | RecordSelector
    | TypedSplice
    | Tick
    | BinaryTick
    | UnboxedSum
    | MultiWayIfWithoutAlternatives
    | Negation
    | Pragma
    | TypedQuote
    | UntypedQuote
    | ArrowProcedure
    | StaticPointer
    | RecursiveStatement
    | ApplicativeStatement
    | ParallelStatementWithoutBlocks
    deriving stock (Bounded, Enum, Eq, Show)

-- | What the traversal does with a node.
type Treatment :: Type
data Treatment
    = -- | The traversal visits the expression that the form of the node holds.
      Enter
    | -- | The traversal leaves the node as it stands and reports nothing.
      PassOver
    | -- | The traversal leaves the node as it stands and reports its region with this reason.
      Skip SkipReason
    deriving stock (Eq, Show)

-- | The treatment of each shape, which every supported GHC series shares.
treatment :: Shape -> Treatment
treatment shape = case shape of
    OverloadedLiteral -> PassOver
    Literal -> PassOver
    Hole -> PassOver
    RecordSelector -> PassOver
    TypedSplice -> PassOver
    Tick -> PassOver
    BinaryTick -> PassOver
    UnboxedSum -> PassOver
    MultiWayIfWithoutAlternatives -> PassOver
    Negation -> Enter
    Pragma -> Enter
    TypedQuote -> Skip TemplateQuote
    UntypedQuote -> Skip TemplateQuote
    ArrowProcedure -> Skip ArrowNotation
    StaticPointer -> Skip StaticForm
    RecursiveStatement -> PassOver
    ApplicativeStatement -> PassOver
    ParallelStatementWithoutBlocks -> PassOver

-- | A typechecked expression by the form that decides how the traversal treats it, with the fields of GHC's constructor.
type TypedForm :: Type
data TypedForm
    = -- | A form that the traversal never enters, such as a literal, a hole, a splice, a tick, or a record selector.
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
    | -- | An expression with the type and evidence arguments and abstractions of a wrapper.
      Wrapped HsWrapper (HsExpr GhcTc)
    | -- | The expansion of a renamed form that the type checker replaced.
      Expansion HsThingRn (HsExpr GhcTc)
    | ConstructorUse ConLike [TcTyVar] [Scaled TcType]
    | -- | A form around one expression, such as a negation or a pragma, with the form around a replacement of that expression.
      Enclosing (LHsExpr GhcTc) (LHsExpr GhcTc -> HsExpr GhcTc)
    | -- | A written notation that the traversal doesn't enter, with the reason that the manifest gives for its region.
      Unentered SkipReason
    | -- | A form by its shape alone, which holds no expression for the traversal.
      Named Shape
    | -- | A form of this shape around one expression, with the form around a replacement of that expression.
      Around Shape (LHsExpr GhcTc) (LHsExpr GhcTc -> HsExpr GhcTc)

-- | A renamed infix form with its operator and operands, or any other renamed expression, since the traversal enters only the expansions of infix forms.
type RenamedForm :: Type
data RenamedForm
    = InfixApplication Fixity (LHsExpr GhcRn) (LHsExpr GhcRn) (LHsExpr GhcRn)
    | LeftSection (LHsExpr GhcRn) (LHsExpr GhcRn)
    | RightSection (LHsExpr GhcRn) (LHsExpr GhcRn)
    | NotInfix

-- | A typechecked statement of a guard or a comprehension by the form that decides how the traversal treats it, with the fields of GHC's constructor that the traversal reads.
type StatementForm :: Type
data StatementForm
    = -- | A statement that the traversal never enters, such as a recursive one.
      OpaqueStatement
    | -- | A statement by its shape alone, which holds no part for the traversal.
      NamedStatement Shape
    | LastStatement (XLastStmt GhcTc GhcTc (LHsExpr GhcTc)) (LHsExpr GhcTc) (Maybe Bool) (SyntaxExpr GhcTc)
    | BindStatement (XBindStmt GhcTc GhcTc (LHsExpr GhcTc)) (LPat GhcTc) (LHsExpr GhcTc)
    | BodyStatement (XBodyStmt GhcTc GhcTc (LHsExpr GhcTc)) (LHsExpr GhcTc) (SyntaxExpr GhcTc) (SyntaxExpr GhcTc)
    | LetStatement (XLetStmt GhcTc GhcTc (LHsExpr GhcTc)) (HsLocalBinds GhcTc)
    | ParallelStatement (XParStmt GhcTc GhcTc (LHsExpr GhcTc)) (NonEmpty (ParStmtBlock GhcTc GhcTc)) (HsExpr GhcTc) (SyntaxExpr GhcTc)
    | -- | A transform statement's qualifiers, its function, and its key, with the statement that replaces them and keeps its other fields.
      TransformStatement [ExprLStmt GhcTc] (LHsExpr GhcTc) (Maybe (LHsExpr GhcTc)) ([ExprLStmt GhcTc] -> LHsExpr GhcTc -> Maybe (LHsExpr GhcTc) -> StmtLR GhcTc GhcTc (LHsExpr GhcTc))
