{- | The syntax that GHC 9.10 spells differently from GHC 9.12 or GHC 9.14, read into the forms and values that the shared modules match on.
Each case over an expression or a statement names every constructor, so a constructor that a later GHC adds stops the compilation until this module reads it into a form.
A form names what a node is and holds the children that the traversal can enter, and the shared module "Infector.Ghc.ExpressionForm" decides what the traversal does with each shape.
The extension constructor of a typechecked statement has a strict field without values.
GHC 9.10 reports an alternative for that constructor as redundant, so the case over statements leaves the constructor out.
-}
module Infector.Ghc.Syntax (
    typedForm,
    renamedForm,
    statementForm,
    wrapExpression,
    multiWayIf,
    parallelStatement,
    rewriteGuardedAlternatives,
    constructorArm,
    integerLiteral,
    writtenName,
    mkFixity,
    importedModules,
    moduleBindings,
    equationPatterns,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Core.DataCon (DataCon)
import GHC.Core.TyCo.Rep (Type)
import GHC.Data.Bag (listToBag)
import GHC.Hs (
    GRHS (GRHS),
    GRHSs (GRHSs),
    GhcPass,
    GhcRn,
    GhcTc,
    HsConDetails (PrefixCon),
    HsExpr (
        ArithSeq,
        ExplicitList,
        ExplicitSum,
        ExplicitTuple,
        ExprWithTySig,
        HsApp,
        HsAppType,
        HsCase,
        HsDo,
        HsEmbTy,
        HsGetField,
        HsIPVar,
        HsIf,
        HsLam,
        HsLet,
        HsLit,
        HsMultiIf,
        HsOverLabel,
        HsOverLit,
        HsPar,
        HsPragE,
        HsProc,
        HsProjection,
        HsRecSel,
        HsStatic,
        HsTypedBracket,
        HsTypedSplice,
        HsUnboundVar,
        HsUntypedBracket,
        HsUntypedSplice,
        HsVar,
        NegApp,
        OpApp,
        RecordCon,
        RecordUpd,
        SectionL,
        SectionR,
        XExpr
    ),
    HsLit (HsInteger),
    HsLocalBindsLR (EmptyLocalBinds),
    HsWrap (HsWrap),
    LGRHS,
    LHsBind,
    LHsBinds,
    LHsExpr,
    LMatch,
    LPat,
    Match (Match),
    ParStmtBlock,
    Pat (ConPat),
    StmtLR (ApplicativeStmt, BindStmt, BodyStmt, LastStmt, LetStmt, ParStmt, RecStmt, TransStmt, trS_by, trS_stmts, trS_using),
    SyntaxExpr,
    XXExprGhcRn (ExpandedThingRn, PopErrCtxt),
    XXExprGhcTc (ConLikeTc, ExpandedThingTc, HsBinTick, HsTick, WrapExpr),
 )
import GHC.Parser.Annotation (getLocA)
import GHC.Tc.Types.Evidence (HsWrapper)
import GHC.Types.Fixity (Fixity (Fixity), FixityDirection)
import GHC.Types.Name (Name)
import GHC.Types.SourceText (SourceText (NoSourceText))
import GHC.Types.SrcLoc (GenLocated (L), SrcSpan)
import GHC.Unit.Module.Env (moduleEnvKeys)
import GHC.Unit.Module.Imported (ImportedMods)
import GHC.Unit.Types (Module)
import Infector.Ghc.ExpressionForm (
    ChildlessShape (ApplicativeStatement, ArrowProcedure, Hole, Literal, MultiWayIfWithoutAlternatives, OverloadedLiteral, ParallelStatementWithoutBlocks, RecordSelector, RecursiveStatement, TypedSplice, UntypedQuote),
    EnclosingShape (BinaryTick, Negation, Pragma, StaticPointer, Tick, TypedQuote, UnboxedSum),
    RenamedForm (InfixApplication, LeftSection, NotInfix, RightSection),
    StatementForm (BindStatement, BodyStatement, LastStatement, LetStatement, NamedStatement, ParallelStatement, TransformStatement),
    TypedForm (Application, Around, Case, Conditional, ConstructorUse, Do, Expansion, Lambda, Let, List, MultiWayIf, Named, Parenthesized, RecordConstruction, Sequence, Signature, Tuple, TypeApplication, Variable, Wrapped),
 )
import Language.Haskell.Syntax.Extension (XMultiIf, XParStmt, dataConCantHappen)

typedForm :: HsExpr GhcTc -> TypedForm
typedForm expression = case expression of
    HsVar _ (L _ identifier) -> Variable identifier
    HsUnboundVar{} -> Named Hole
    HsRecSel{} -> Named RecordSelector
    HsOverLabel impossible _ _ -> dataConCantHappen impossible
    HsIPVar impossible _ -> dataConCantHappen impossible
    HsOverLit{} -> Named OverloadedLiteral
    HsLit{} -> Named Literal
    HsLam extension variant group -> Lambda extension variant group
    HsApp extension applied argument -> Application extension applied argument
    HsAppType argument applied syntax -> TypeApplication argument applied syntax
    OpApp impossible _ _ _ -> dataConCantHappen impossible
    NegApp extension inner negation -> Around Negation inner (\rewritten -> NegApp extension rewritten negation)
    HsPar extension inner -> Parenthesized extension inner
    SectionL impossible _ _ -> dataConCantHappen impossible
    SectionR impossible _ _ -> dataConCantHappen impossible
    ExplicitTuple extension arguments boxity -> Tuple extension arguments boxity
    ExplicitSum extension alternative arity inner -> Around UnboxedSum inner (ExplicitSum extension alternative arity)
    HsCase extension scrutinee group -> Case extension scrutinee group
    HsIf extension condition consequent alternative -> Conditional extension condition consequent alternative
    HsMultiIf extension alternatives -> maybe (Named MultiWayIfWithoutAlternatives) (MultiWayIf extension) (nonEmpty alternatives)
    HsLet extension binds inner -> Let extension binds inner
    HsDo extension flavour qualifiers -> Do extension flavour qualifiers
    ExplicitList extension elements -> List extension elements
    RecordCon extension constructor fields -> RecordConstruction extension constructor fields
    RecordUpd impossible _ _ -> dataConCantHappen impossible
    HsGetField impossible _ _ -> dataConCantHappen impossible
    HsProjection impossible _ -> dataConCantHappen impossible
    ExprWithTySig extension inner signature -> Signature extension inner signature
    ArithSeq extension conversion terms -> Sequence extension conversion terms
    HsTypedBracket extension inner -> Around TypedQuote inner (HsTypedBracket extension)
    HsUntypedBracket{} -> Named UntypedQuote
    HsTypedSplice{} -> Named TypedSplice
    HsUntypedSplice impossible _ -> dataConCantHappen impossible
    HsProc{} -> Named ArrowProcedure
    HsStatic extension inner -> Around StaticPointer inner (HsStatic extension)
    HsPragE extension pragma inner -> Around Pragma inner (HsPragE extension pragma)
    HsEmbTy impossible _ -> dataConCantHappen impossible
    XExpr extension -> case extension of
        WrapExpr (HsWrap wrapper inner) -> Wrapped wrapper inner
        ExpandedThingTc original expanded -> Expansion original expanded
        ConLikeTc constructor variables arguments -> ConstructorUse constructor variables arguments
        HsTick tickish inner -> Around Tick inner (XExpr . HsTick tickish)
        HsBinTick whenTrue whenFalse inner -> Around BinaryTick inner (XExpr . HsBinTick whenTrue whenFalse)

renamedForm :: HsExpr GhcRn -> RenamedForm
renamedForm expression = case expression of
    OpApp fixity left operator right -> InfixApplication fixity left operator right
    SectionL _ left operator -> LeftSection left operator
    SectionR _ operator right -> RightSection operator right
    HsVar{} -> NotInfix
    HsUnboundVar{} -> NotInfix
    HsRecSel{} -> NotInfix
    HsOverLabel{} -> NotInfix
    HsIPVar{} -> NotInfix
    HsOverLit{} -> NotInfix
    HsLit{} -> NotInfix
    HsLam{} -> NotInfix
    HsApp{} -> NotInfix
    HsAppType{} -> NotInfix
    NegApp{} -> NotInfix
    HsPar{} -> NotInfix
    ExplicitTuple{} -> NotInfix
    ExplicitSum{} -> NotInfix
    HsCase{} -> NotInfix
    HsIf{} -> NotInfix
    HsMultiIf{} -> NotInfix
    HsLet{} -> NotInfix
    HsDo{} -> NotInfix
    ExplicitList{} -> NotInfix
    RecordCon{} -> NotInfix
    RecordUpd{} -> NotInfix
    HsGetField{} -> NotInfix
    HsProjection{} -> NotInfix
    ExprWithTySig{} -> NotInfix
    ArithSeq{} -> NotInfix
    HsTypedBracket{} -> NotInfix
    HsUntypedBracket{} -> NotInfix
    HsTypedSplice{} -> NotInfix
    HsUntypedSplice{} -> NotInfix
    HsProc{} -> NotInfix
    HsStatic{} -> NotInfix
    HsPragE{} -> NotInfix
    HsEmbTy{} -> NotInfix
    XExpr extension -> case extension of
        ExpandedThingRn{} -> NotInfix
        PopErrCtxt{} -> NotInfix

statementForm :: StmtLR GhcTc GhcTc (LHsExpr GhcTc) -> StatementForm
statementForm statement = case statement of
    LastStmt extension result stripped ret -> LastStatement extension result stripped ret
    BindStmt extension pattern_ value -> BindStatement extension pattern_ value
    BodyStmt extension condition sequencing guarding -> BodyStatement extension condition sequencing guarding
    LetStmt extension binds -> LetStatement extension binds
    ParStmt extension blocks mzip bind -> maybe (NamedStatement ParallelStatementWithoutBlocks) (\present -> ParallelStatement extension present mzip bind) (nonEmpty blocks)
    TransStmt{trS_stmts = qualifiers, trS_using = using, trS_by = key} -> TransformStatement qualifiers using key (\rewrittenQualifiers rewrittenUsing rewrittenKey -> statement{trS_stmts = rewrittenQualifiers, trS_using = rewrittenUsing, trS_by = rewrittenKey})
    ApplicativeStmt{} -> NamedStatement ApplicativeStatement
    RecStmt{} -> NamedStatement RecursiveStatement

-- | The expression under the wrapper, which GHC 9.10 holds in one field of its constructor.
wrapExpression :: HsWrapper -> HsExpr GhcTc -> HsExpr GhcTc
wrapExpression wrapper = XExpr . WrapExpr . HsWrap wrapper

multiWayIf :: XMultiIf GhcTc -> NonEmpty (LGRHS GhcTc (LHsExpr GhcTc)) -> HsExpr GhcTc
multiWayIf extension = HsMultiIf extension . toList

-- | A parallel statement with these branches, which GHC 9.10 holds as a list that its parser never leaves empty.
parallelStatement :: XParStmt GhcTc GhcTc (LHsExpr GhcTc) -> NonEmpty (ParStmtBlock GhcTc GhcTc) -> HsExpr GhcTc -> SyntaxExpr GhcTc -> StmtLR GhcTc GhcTc (LHsExpr GhcTc)
parallelStatement extension blocks = ParStmt extension (toList blocks)

-- | Rewrite the guarded alternatives of a right-hand side, which GHC 9.10 holds as a list that its parser never leaves empty.
rewriteGuardedAlternatives :: (Applicative f) => (NonEmpty alternative -> f (NonEmpty alternative)) -> [alternative] -> f [alternative]
rewriteGuardedAlternatives rewrite = maybe (pure []) (fmap toList . rewrite) . nonEmpty

-- | The constructor and the body of a case alternative that matches a constructor without arguments, with one body that no guard or binding encloses.
constructorArm :: LMatch GhcTc (LHsExpr GhcTc) -> Maybe (DataCon, LHsExpr GhcTc)
constructorArm (L _ (Match _ _ [L _ (ConPat _ (L _ (RealDataCon constructor)) (PrefixCon [] []))] (GRHSs _ [L _ (GRHS _ [] body)] (EmptyLocalBinds _)))) = Just (constructor, body)
constructorArm _ = Nothing

-- | The value of an integer literal that the type checker wrote, with its literal type.
integerLiteral :: HsExpr GhcTc -> Maybe (Integer, Type)
integerLiteral (HsLit _ (HsInteger _ value literalType)) = Just (value, literalType)
integerLiteral _ = Nothing

-- | The name that a renamed occurrence refers to, which GHC 9.10 keeps alone.
writtenName :: Name -> Name
writtenName name = name

-- | The fixity of this precedence and direction, which GHC 9.10 holds with the source text of a declaration.
mkFixity :: Int -> FixityDirection -> Fixity
mkFixity = Fixity NoSourceText

-- | The modules that a module imports, which GHC 9.10 keys in a module environment.
importedModules :: ImportedMods -> [Module]
importedModules = moduleEnvKeys

-- | Bindings in the bag that GHC 9.10 holds a module's bindings in.
moduleBindings :: [LHsBind GhcTc] -> LHsBinds GhcTc
moduleBindings = listToBag

{- | The patterns of an equation, with the span that identifies them in the renamed and in the typechecked module.
GHC 9.10 gives the pattern list no location of its own, so the location of the equation identifies the patterns.
-}
equationPatterns :: LMatch (GhcPass pass) (LHsExpr (GhcPass pass)) -> (SrcSpan, [LPat (GhcPass pass)])
equationPatterns equation@(L _ (Match _ _ patterns _)) = (getLocA equation, patterns)
