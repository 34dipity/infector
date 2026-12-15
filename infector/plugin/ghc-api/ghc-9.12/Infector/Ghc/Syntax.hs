{- | The syntax that GHC 9.12 spells differently from GHC 9.14, read into the forms and values that the shared modules match on.
Each case over an expression names every constructor, so a constructor that a later GHC adds stops the compilation until this module decides about it.
-}
module Infector.Ghc.Syntax (
    typedForm,
    renamedForm,
    multiWayIf,
    rewriteGuardedAlternatives,
    constructorArm,
    integerLiteral,
    writtenName,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Core.DataCon (DataCon)
import GHC.Core.TyCo.Rep (Type)
import GHC.Hs (
    GRHS (GRHS),
    GRHSs (GRHSs),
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
        HsForAll,
        HsFunArr,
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
        HsQual,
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
    LGRHS,
    LHsExpr,
    LMatch,
    Match (Match),
    Pat (ConPat),
    XXExprGhcRn (ExpandedThingRn, HsRecSelRn, PopErrCtxt),
 )
import GHC.Types.Name (Name)
import GHC.Types.SrcLoc (GenLocated (L))
import Infector.Ghc.ExpressionForm (
    RenamedForm (InfixApplication, LeftSection, NotInfix, RightSection),
    TypedForm (Application, Case, Conditional, Do, Extension, Inert, Lambda, Let, List, MultiWayIf, Parenthesized, RecordConstruction, Sequence, Signature, Tuple, TypeApplication, Variable),
 )
import Language.Haskell.Syntax.Extension (XMultiIf, dataConCantHappen)

typedForm :: HsExpr GhcTc -> TypedForm
typedForm expression = case expression of
    HsVar _ (L _ identifier) -> Variable identifier
    HsOverLabel impossible _ -> dataConCantHappen impossible
    HsIPVar impossible _ -> dataConCantHappen impossible
    HsOverLit{} -> Inert
    HsLit{} -> Inert
    HsLam extension variant group -> Lambda extension variant group
    HsApp extension applied argument -> Application extension applied argument
    HsAppType argument applied syntax -> TypeApplication argument applied syntax
    OpApp impossible _ _ _ -> dataConCantHappen impossible
    NegApp{} -> Inert
    HsPar extension inner -> Parenthesized extension inner
    SectionL impossible _ _ -> dataConCantHappen impossible
    SectionR impossible _ _ -> dataConCantHappen impossible
    ExplicitTuple extension arguments boxity -> Tuple extension arguments boxity
    ExplicitSum{} -> Inert
    HsCase extension scrutinee group -> Case extension scrutinee group
    HsIf extension condition consequent alternative -> Conditional extension condition consequent alternative
    HsMultiIf extension alternatives -> maybe Inert (MultiWayIf extension) (nonEmpty alternatives)
    HsLet extension binds inner -> Let extension binds inner
    HsDo extension flavour qualifiers -> Do extension flavour qualifiers
    ExplicitList extension elements -> List extension elements
    RecordCon extension constructor fields -> RecordConstruction extension constructor fields
    RecordUpd impossible _ _ -> dataConCantHappen impossible
    HsGetField impossible _ _ -> dataConCantHappen impossible
    HsProjection impossible _ -> dataConCantHappen impossible
    ExprWithTySig extension inner signature -> Signature extension inner signature
    ArithSeq extension conversion terms -> Sequence extension conversion terms
    HsTypedBracket{} -> Inert
    HsUntypedBracket{} -> Inert
    HsTypedSplice{} -> Inert
    HsUntypedSplice impossible _ -> dataConCantHappen impossible
    HsProc{} -> Inert
    HsStatic{} -> Inert
    HsPragE{} -> Inert
    HsEmbTy impossible _ -> dataConCantHappen impossible
    HsUnboundVar{} -> Inert
    HsForAll impossible _ _ -> dataConCantHappen impossible
    HsQual impossible _ _ -> dataConCantHappen impossible
    HsFunArr impossible _ _ _ -> dataConCantHappen impossible
    XExpr extension -> Extension extension

renamedForm :: HsExpr GhcRn -> RenamedForm
renamedForm expression = case expression of
    OpApp fixity left operator right -> InfixApplication fixity left operator right
    SectionL _ left operator -> LeftSection left operator
    SectionR _ operator right -> RightSection operator right
    HsVar{} -> NotInfix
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
    HsUnboundVar{} -> NotInfix
    HsForAll{} -> NotInfix
    HsQual{} -> NotInfix
    HsFunArr{} -> NotInfix
    XExpr extension -> case extension of
        ExpandedThingRn{} -> NotInfix
        PopErrCtxt{} -> NotInfix
        HsRecSelRn{} -> NotInfix

multiWayIf :: XMultiIf GhcTc -> NonEmpty (LGRHS GhcTc (LHsExpr GhcTc)) -> HsExpr GhcTc
multiWayIf extension = HsMultiIf extension . toList

-- | Rewrite the guarded alternatives of a right-hand side, which GHC 9.12 holds as a list that its parser never leaves empty.
rewriteGuardedAlternatives :: (Applicative f) => (NonEmpty alternative -> f (NonEmpty alternative)) -> [alternative] -> f [alternative]
rewriteGuardedAlternatives rewrite = maybe (pure []) (fmap toList . rewrite) . nonEmpty

-- | The constructor and the body of a case alternative that matches a constructor without arguments, with one body that no guard or binding encloses.
constructorArm :: LMatch GhcTc (LHsExpr GhcTc) -> Maybe (DataCon, LHsExpr GhcTc)
constructorArm (L _ (Match _ _ (L _ [L _ (ConPat _ (L _ (RealDataCon constructor)) (PrefixCon [] []))]) (GRHSs _ [L _ (GRHS _ [] body)] (EmptyLocalBinds _)))) = Just (constructor, body)
constructorArm _ = Nothing

-- | The value of an integer literal that the type checker wrote, with its literal type.
integerLiteral :: HsExpr GhcTc -> Maybe (Integer, Type)
integerLiteral (HsLit _ (HsInteger _ value literalType)) = Just (value, literalType)
integerLiteral _ = Nothing

-- | The name that a renamed occurrence refers to, which GHC 9.12 keeps alone.
writtenName :: Name -> Name
writtenName name = name
