{-# LANGUAGE DerivingStrategies #-}

{- | The traversal of a typechecked module that reaches each use of an identifier in the forms that the plugin covers.
It visits source function and pattern bindings, including written class defaults, instance methods, and local declarations in @where@ clauses, @let@ expressions, and @let@ guards.
It visits arguments, infix operands, list and tuple elements, arithmetic sequence terms, and expressions inside parentheses or type signatures.
It retains GHC's type and evidence wrappers around the expressions it visits.
It visits results, qualifiers, and transform functions in list and monad comprehensions.
It also visits the condition and branches of an @if@ expression.
It also descends into the scrutinee and the alternatives of @case@ expressions, @let@ expressions, the bodies of all three lambda variants, and both sections.
It follows ordinary do blocks and overloaded list expansions and matches each use to a written identifier by name and span.
It skips every other form without descending into it.
Each case names every form of 'TypedForm', 'RenamedForm', or 'StatementForm'.
The reading of GHC's syntax into those forms names every constructor, so a constructor that a later GHC adds stops the compilation until the traversal decides about it.
-}
module Infector.Ghc.Ast (
    Occurrence (..),
    Visitor (..),
    ConditionPosition (..),
    booleanOperands,
    rewriteOccurrences,
    boundaryOperand,
) where

import Control.Applicative ((<|>))
import Control.Monad ((<$!>))
import Data.Char (isControl, ord)
import Data.Data (Data, cast, gmapQ)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Traversable (mapAccumR)
import GHC.Builtin.Names (gHC_CLASSES, negateName)
import GHC.Builtin.Types (charTy, doubleTy, floatTy, intTy, integerTy, wordTy)
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.Type (splitFunTy_maybe)
import GHC.Data.FastString (unpackFS)
import GHC.Data.Strict qualified as Strict
import GHC.Hs (
    AbsBinds (abs_binds),
    ArithSeqInfo (From, FromThen, FromThenTo, FromTo),
    ExprLStmt,
    GRHS (GRHS),
    GRHSs (GRHSs),
    GhcPass,
    GhcRn,
    GhcTc,
    HsBindLR (FunBind, PatBind, PatSynBind, VarBind, XHsBindsLR, fun_id, fun_matches, pat_lhs, pat_rhs),
    HsDoFlavour (DoExpr, ListComp, MonadComp),
    HsExpr (
        ArithSeq,
        ExplicitList,
        ExplicitTuple,
        ExprWithTySig,
        HsApp,
        HsAppType,
        HsCase,
        HsDo,
        HsIf,
        HsLam,
        HsLet,
        HsLit,
        HsOverLit,
        HsPar,
        HsVar,
        NegApp,
        OpApp,
        RecordCon,
        RecordUpd,
        SectionL,
        SectionR,
        XExpr
    ),
    HsFieldBind (hfbPun, hfbRHS),
    HsGroup,
    HsLit (HsChar),
    HsLocalBindsLR (EmptyLocalBinds, HsIPBinds, HsValBinds),
    HsOverLit (OverLit),
    HsRecField,
    HsRecFields (rec_dotdot, rec_flds),
    HsRecordBinds,
    HsThingRn (OrigExpr, OrigPat, OrigStmt),
    HsTupArg (Missing, Present),
    HsValBindsLR (ValBinds, XValBindsLR),
    LGRHS,
    LHsBind,
    LHsExpr,
    LHsRecUpdFields (OverloadedRecUpdFields, RegularRecUpdFields),
    LPat,
    Match (Match),
    MatchGroup (MG),
    MatchGroupTc (mg_origin),
    NHsValBindsLR (NValBinds),
    OverLitRn (OverLitRn),
    OverLitTc (OverLitTc),
    OverLitVal (HsFractional, HsIntegral),
    ParStmtBlock (ParStmtBlock),
    RecFieldsDotDot (unRecFieldsDotDot),
    StmtLR (BindStmt, BodyStmt, LastStmt, LetStmt),
    SyntaxExpr,
    SyntaxExprRn (SyntaxExprRn),
    SyntaxExprTc (SyntaxExprTc, syn_expr),
    XXExprGhcTc (ConLikeTc, ExpandedThingTc),
 )
import GHC.Hs.Syn.Type (hsExprType)
import GHC.Hs.Utils (CollectFlag (CollNoDictBinders), collectPatBinders)
import GHC.HsToCore.Utils (isTrueLHsExpr)
import GHC.Parser.Annotation (getLocA, noLocA)
import GHC.Tc.Types (TcM)
import GHC.Tc.Types.Evidence (HsWrapper (WpTyApp), idHsWrapper, (<.>))
import GHC.Types.Basic (isGenerated)
import GHC.Types.Fixity (Fixity, FixityDirection (InfixR), compareFixity)
import GHC.Types.Name (Name, getName, getOccName, nameModule_maybe)
import GHC.Types.Name.Occurrence (OccName, isDerivedOccName, occNameString)
import GHC.Types.SourceText (FractionalLit (fl_text), IntegralLit (il_value), SourceText (SourceText))
import GHC.Types.SrcLoc (BufSpan, GenLocated (L), RealSrcSpan, SrcSpan (RealSrcSpan), unLoc)
import GHC.Types.Var (Id, varName)
import Infector.Ghc.ExpressionForm (
    RenamedForm (InfixApplication, LeftSection, NotInfix, RightSection),
    Shape,
    StatementForm (BindStatement, BodyStatement, LastStatement, LetStatement, NamedStatement, OpaqueStatement, ParallelStatement, TransformStatement),
    Treatment (Enter, PassOver, Skip),
    TypedForm (Application, Around, Case, Conditional, ConstructorUse, Do, Enclosing, Expansion, Inert, Lambda, Let, List, MultiWayIf, Named, Parenthesized, RecordConstruction, Sequence, Signature, Tuple, TypeApplication, Unentered, Variable, Wrapped),
    treatment,
 )
import Infector.Ghc.MethodDeclarations (MethodDeclarations, methodParent)
import Infector.Ghc.Syntax (mkFixity, multiWayIf, parallelStatement, renamedForm, rewriteGuardedAlternatives, statementForm, typedForm, wrapExpression, writtenName)
import Infector.Protocol.Manifest (SkipReason (UnexpandedDo))
import Language.Haskell.Syntax.Extension (XOverLit)

-- | A use of an identifier that the traversal reaches.
type Occurrence :: Type
data Occurrence = Occurrence
    { occurrenceNode :: LHsExpr GhcTc
    -- ^ The located node of the use, with its wrappers.
    , occurrenceNameSpan :: SrcSpan
    -- ^ The written name with its qualification and delimiters.
    , occurrenceWrapper :: HsWrapper
    -- ^ The type and evidence arguments needed by the replacement.
    , occurrenceName :: Name
    , occurrencePatternInput :: Bool
    , occurrenceDeclarations :: NonEmpty Text
    -- ^ The declarations that enclose the use, outermost first.
    , occurrenceBooleanFixityConflict :: Bool
    , occurrenceLiteral :: Maybe Literal
    , occurrenceRightSectionOperator :: Bool
    -- ^ Whether the use is the operator of the right section that the traversal last entered.
    }

-- | Actions on written identifiers and Boolean conditions.
type Visitor :: Type
data Visitor = Visitor
    { visitIdentifier :: Occurrence -> TcM (LHsExpr GhcTc)
    , visitRegion :: LHsExpr GhcTc -> Maybe (TcM (LHsExpr GhcTc) -> TcM (LHsExpr GhcTc))
    , visitAlternatives :: NonEmpty (LGRHS GhcTc (LHsExpr GhcTc)) -> Maybe (TcM (NonEmpty (LGRHS GhcTc (LHsExpr GhcTc))) -> TcM (NonEmpty (LGRHS GhcTc (LHsExpr GhcTc))))
    , operandAt :: SrcSpan -> Maybe ConditionPosition
    , visitCondition :: NonEmpty Text -> Bool -> ConditionPosition -> LHsExpr GhcTc -> LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
    , visitSkipped :: SkipReason -> SrcSpan -> TcM ()
    -- ^ Called with each written form that the traversal reaches and doesn't enter.
    }

type ConditionPosition :: Type
data ConditionPosition = Predicate | FunctionArgument deriving stock (Eq, Ord)

-- | Record only operands of written applications of the standard Boolean connectives.
booleanOperands :: HsGroup GhcRn -> SrcSpan -> Maybe ConditionPosition
booleanOperands declarations = at
  where
    positions = Map.fromListWith min (collect declarations)
    at (RealSrcSpan span' buffer) = Map.lookup (span', buffer) positions
    at _ = Nothing
    collect :: (Data a) => a -> [((RealSrcSpan, Strict.Maybe BufSpan), ConditionPosition)]
    collect node = [((span', buffer), form) | (form, operand) <- operands, RealSrcSpan span' buffer <- [getLocA operand]] <> concat (gmapQ collect node)
      where
        operands = case cast node :: Maybe (HsExpr GhcRn) of
            Just (OpApp _ left op right) | standard op -> [(Predicate, left), (Predicate, right)]
            Just (SectionL _ left op) | standard op -> [(Predicate, left)]
            Just (SectionR _ op right) | standard op -> [(Predicate, right)]
            Just (HsApp _ applied arg) | booleanFunction applied -> [(FunctionArgument, arg)]
            _ -> []
    booleanFunction (L _ (HsApp _ headNode _)) = standard headNode
    booleanFunction node = standard node
    standard :: LHsExpr GhcRn -> Bool
    standard (L _ (HsVar _ (L _ written))) = nameModule_maybe name == Just gHC_CLASSES && occNameString (getOccName name) `elem` ["&&", "||"]
      where
        name = writtenName written
    standard (L _ (HsPar _ inner)) = standard inner
    standard _ = False

conditionExpression :: Visitor -> Context -> LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
conditionExpression visit context node = do
    rewritten <- expression visit context node
    visitCondition visit (contextDeclarations context) (contextPatternInput context) Predicate node rewritten

-- | What the traversal knows at a node about the nodes that enclose it.
type Context :: Type
data Context = Context
    { contextDeclarations :: NonEmpty Text
    , contextPatternInput :: Bool
    , contextLiteral :: Maybe (SrcSpan, Literal)
    , contextBooleanFixityConflicts :: [SrcSpan]
    , contextSectionOperator :: Maybe SrcSpan
    -- ^ The span of the operator of the right section that the traversal last entered, if it entered one since the last expansion of an infix operator or a left section.
    }

{- | The binding with each use of an identifier that the traversal reaches replaced by what the action gives for it.
The traversal evaluates every node that it rebuilds before the node's parent, so the result holds no unevaluated rebuild.
-}
rewriteOccurrences :: MethodDeclarations -> Visitor -> LHsBind GhcTc -> TcM (LHsBind GhcTc)
rewriteOccurrences methods visit = binding methods visit []

-- | A binding of a group below the declarations with these names, outermost first.
binding :: MethodDeclarations -> Visitor -> [Text] -> LHsBind GhcTc -> TcM (LHsBind GhcTc)
binding methods visit enclosing (L location bind) =
    L location <$!> case bind of
        FunBind{fun_id = name, fun_matches = matches} ->
            let identifier = unLoc name
                parent = methodParent methods matches
             in (\rewritten -> bind{fun_matches = rewritten}) <$!> function visit (enclosing <> toList parent) identifier matches
        PatBind{pat_lhs = pat, pat_rhs = rhs}
            | Just path <- patternPath enclosing pat -> (\rewritten -> bind{pat_rhs = rewritten}) <$!> guardedRightHandSides visit (bindingContext path) rhs
            | otherwise -> pure bind
        VarBind{} -> pure bind
        PatSynBind{} -> pure bind
        XHsBindsLR abstraction -> (\rewritten -> XHsBindsLR abstraction{abs_binds = rewritten}) <$!> traverse (binding methods visit enclosing) (abs_binds abstraction)

patternPath :: [Text] -> LPat GhcTc -> Maybe (NonEmpty Text)
patternPath enclosing pat
    | RealSrcSpan{} <- getLocA pat
    , not (any isDerivedOccName names) = case names of
        [] -> NonEmpty.nonEmpty enclosing
        _ -> Just (NonEmpty.prependList enclosing (groupName :| []))
    | otherwise = Nothing
  where
    names = map getOccName (collectPatBinders CollNoDictBinders pat)
    groupName = Text.intercalate (Text.pack ", ") (map (Text.pack . occNameString) names)

bindingContext :: NonEmpty Text -> Context
bindingContext path = Context{contextDeclarations = path, contextPatternInput = False, contextSectionOperator = Nothing, contextLiteral = Nothing, contextBooleanFixityConflicts = []}

-- | The matches of a function binding with this identifier, entered below its name when a user wrote that name.
function :: Visitor -> [Text] -> Id -> MatchGroup GhcTc (LHsExpr GhcTc) -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
function visit enclosing identifier matches@(MG extension _)
    | isGenerated (mg_origin extension) || isDerivedOccName name = pure matches
    | otherwise = matchGroup visit (bindingContext (NonEmpty.prependList enclosing (Text.pack (occNameString name) :| []))) matches
  where
    name :: OccName
    name = getOccName identifier

matchGroup :: Visitor -> Context -> MatchGroup GhcTc (LHsExpr GhcTc) -> TcM (MatchGroup GhcTc (LHsExpr GhcTc))
matchGroup visit context (MG extension (L location matches)) = MG extension . L location <$!> traverse (located (match visit context)) matches

match :: Visitor -> Context -> Match GhcTc (LHsExpr GhcTc) -> TcM (Match GhcTc (LHsExpr GhcTc))
match visit context (Match extension matchContext patterns right) = Match extension matchContext patterns <$!> guardedRightHandSides visit context right

guardedRightHandSides :: Visitor -> Context -> GRHSs GhcTc (LHsExpr GhcTc) -> TcM (GRHSs GhcTc (LHsExpr GhcTc))
guardedRightHandSides visit context (GRHSs extension alternatives binds) = do
    rewrittenAlternatives <- rewriteGuardedAlternatives (guardedAlternatives visit context) alternatives
    rewrittenBinds <- localBinds visit (toList (contextDeclarations context)) binds
    pure $! GRHSs extension rewrittenAlternatives rewrittenBinds

-- | A later unconditional alternative preserves exhaustiveness when an earlier guard changes.
guardedAlternatives :: Visitor -> Context -> NonEmpty (LGRHS GhcTc (LHsExpr GhcTc)) -> TcM (NonEmpty (LGRHS GhcTc (LHsExpr GhcTc)))
guardedAlternatives visit context alternatives = fromMaybe id (visitAlternatives visit alternatives) (traverse rewrite (snd (mapAccumR fallback False alternatives)))
  where
    fallback :: Bool -> LGRHS GhcTc (LHsExpr GhcTc) -> (Bool, (Bool, LGRHS GhcTc (LHsExpr GhcTc)))
    fallback later branch@(L _ (GRHS _ guards _)) = (later || all unconditional guards, (later, branch))
    unconditional :: ExprLStmt GhcTc -> Bool
    unconditional (L _ (BodyStmt _ predicate _ _)) = isJust (isTrueLHsExpr predicate)
    unconditional _ = False
    rewrite :: (Bool, LGRHS GhcTc (LHsExpr GhcTc)) -> TcM (LGRHS GhcTc (LHsExpr GhcTc))
    rewrite (later, branch) = located (guardedRightHandSide visit context later) branch

guardedRightHandSide :: Visitor -> Context -> Bool -> GRHS GhcTc (LHsExpr GhcTc) -> TcM (GRHS GhcTc (LHsExpr GhcTc))
guardedRightHandSide visit context later (GRHS extension guards body) = do
    let guarded _ (BodyStmt ext predicate sequencing guarding) = do
            rewritten <- expression visit guardContext predicate
            switched <- visitCondition visit (contextDeclarations context) (contextPatternInput context || not later) Predicate predicate rewritten
            pure (BodyStmt ext switched sequencing guarding)
        guarded site other = statement visit False guardContext site other
        guardContext = context{contextPatternInput = True}
    rewrittenGuards <- traverse (statementAt guarded) guards
    rewrittenBody <- expression visit context body
    pure $! GRHS extension rewrittenGuards rewrittenBody

statements :: Visitor -> Bool -> Context -> [ExprLStmt GhcTc] -> TcM [ExprLStmt GhcTc]
statements visit filters context = traverse (statementAt (statement visit filters context))

-- | Rewrites a statement, given its span, and keeps its location.
statementAt :: (SrcSpan -> StmtLR GhcTc GhcTc (LHsExpr GhcTc) -> TcM (StmtLR GhcTc GhcTc (LHsExpr GhcTc))) -> ExprLStmt GhcTc -> TcM (ExprLStmt GhcTc)
statementAt rewrite node = located (rewrite (getLocA node)) node

-- | Visit the written expressions in a guard or comprehension statement at this span.
statement :: Visitor -> Bool -> Context -> SrcSpan -> StmtLR GhcTc GhcTc (LHsExpr GhcTc) -> TcM (StmtLR GhcTc GhcTc (LHsExpr GhcTc))
statement visit filters context site original = case statementForm original of
    BodyStatement extension condition sequencing guarding -> (\rewritten -> BodyStmt extension rewritten sequencing guarding) <$!> (if filters then conditionExpression else expression) visit context condition
    LastStatement extension result stripped ret -> (\rewritten -> LastStmt extension rewritten stripped ret) <$!> expression visit context result
    BindStatement extension pattern_ value -> BindStmt extension pattern_ <$!> expression visit context value
    LetStatement extension binds -> LetStmt extension <$!> localBinds visit (toList (contextDeclarations context)) binds
    ParallelStatement extension blocks mzip bind -> (\rewritten -> parallelStatement extension rewritten mzip bind) <$!> traverse parallelBlock blocks
    TransformStatement qualifiers using key rebuild -> do
        rewrittenQualifiers <- statements visit filters context qualifiers
        rewrittenUsing <- expression visit context using
        rewrittenKey <- traverse (expression visit context) key
        pure $! rebuild rewrittenQualifiers rewrittenUsing rewrittenKey
    OpaqueStatement -> pure original
    NamedStatement shape -> treated visit site shape original (pure original)
  where
    parallelBlock :: ParStmtBlock GhcTc GhcTc -> TcM (ParStmtBlock GhcTc GhcTc)
    parallelBlock (ParStmtBlock extension qualifiers binders ret) = (\rewritten -> ParStmtBlock extension rewritten binders ret) <$!> statements visit filters context qualifiers

{- | The bindings of a @where@ or @let@ clause below the declarations with these names, outermost first.
The type checker holds value bindings as 'NValBinds' alone, so the traversal skips the renamer's form 'ValBinds' like every other form that it doesn't cover.
-}
localBinds :: Visitor -> [Text] -> HsLocalBindsLR GhcTc GhcTc -> TcM (HsLocalBindsLR GhcTc GhcTc)
localBinds visit enclosing = mapLocalBinds (binding mempty visit enclosing)

mapLocalBinds :: (LHsBind GhcTc -> TcM (LHsBind GhcTc)) -> HsLocalBindsLR GhcTc GhcTc -> TcM (HsLocalBindsLR GhcTc GhcTc)
mapLocalBinds rewrite binds = case binds of
    HsValBinds extension (XValBindsLR (NValBinds groups signatures)) ->
        (\rewritten -> HsValBinds extension (XValBindsLR (NValBinds rewritten signatures))) <$!> traverse (\(flag, group) -> (flag,) <$!> traverse rewrite group) groups
    HsValBinds _ ValBinds{} -> pure binds
    HsIPBinds{} -> pure binds
    EmptyLocalBinds{} -> pure binds

expression :: Visitor -> Context -> LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
expression visit context node = fromMaybe id (visitRegion visit node) (expressionAt visit context node)

expressionAt :: Visitor -> Context -> LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
expressionAt visit context node
    | Just form <- operandAt visit here = do
        let inner position = if position == here then Nothing else operandAt visit position
        rewritten <- expressionBody visit{operandAt = inner} context node
        visitCondition visit (contextDeclarations context) (contextPatternInput context) form node rewritten
    | otherwise = expressionBody visit context node
  where
    here = getLocA node

expressionBody :: Visitor -> Context -> LHsExpr GhcTc -> TcM (LHsExpr GhcTc)
expressionBody visit context node@(L location body) = case typedForm body of
    Inert -> skip
    Variable _ -> visitIdentifierOr skip
    Lambda extension variant group -> rebuilt (HsLam extension variant <$!> matchGroup visit context group)
    Application extension applied argument -> rebuilt $ do
        rewrittenFunction <- expression visit (applicationContext context applied argument) applied
        rewrittenArgument <- expression visit context argument
        pure $! HsApp extension rewrittenFunction rewrittenArgument
    TypeApplication argument applied syntax -> visitIdentifierOr (rebuilt ((\rewritten -> HsAppType argument rewritten syntax) <$!> expression visit context applied))
    Parenthesized extension inner -> rebuilt (HsPar extension <$!> expression visit context inner)
    Tuple extension arguments boxity -> rebuilt ((\parts -> ExplicitTuple extension parts boxity) <$!> traverse tupleArgument arguments)
    Case extension scrutinee group -> rebuilt $ do
        rewrittenScrutinee <- expression visit context{contextPatternInput = True} scrutinee
        rewrittenGroup <- matchGroup visit context group
        pure $! HsCase extension rewrittenScrutinee rewrittenGroup
    Conditional extension condition consequent alternative -> rebuilt $ do
        rewrittenCondition <- conditionExpression visit context condition
        rewrittenConsequent <- expression visit context consequent
        rewrittenAlternative <- expression visit context alternative
        pure $! HsIf extension rewrittenCondition rewrittenConsequent rewrittenAlternative
    MultiWayIf extension alternatives -> rebuilt (multiWayIf extension <$!> guardedAlternatives visit context alternatives)
    Let extension binds inner -> rebuilt $ do
        rewrittenBinds <- localBinds visit (toList (contextDeclarations context)) binds
        rewrittenInner <- expression visit context inner
        pure $! HsLet extension rewrittenBinds rewrittenInner
    Do extension flavour qualifiers
        | flavour `elem` [ListComp, MonadComp] -> rebuilt (HsDo extension flavour <$!> located (statements visit (flavour == ListComp) context) qualifiers)
        | otherwise -> node <$ visitSkipped visit UnexpandedDo (getLocA node)
    List extension elements -> rebuilt (ExplicitList extension <$!> traverse (expression visit context) elements)
    RecordConstruction extension constructor fields -> visitIdentifierOr (rebuilt (RecordCon extension constructor <$!> recordFields fields))
    Signature extension inner signature -> rebuilt ((\rewritten -> ExprWithTySig extension rewritten signature) <$!> expression visit context inner)
    Sequence extension conversion terms -> rebuilt (ArithSeq extension conversion <$!> sequenceTerms terms)
    Wrapped wrapper inner -> visitIdentifierOr (rebuilt (wrapExpression wrapper . unLoc <$!> expression visit context (L location inner)))
    Expansion original expanded -> case original of
        OrigExpr written@(HsDo _ DoExpr{} _) -> fromWritten written
        OrigExpr written@ExplicitList{} -> fromWritten written
        OrigExpr (RecordUpd _ record fields)
            | HsLet ext binds result <- expanded -> do
                rewrittenBinds <- mapLocalBinds (updateBinding select) binds
                rewrittenResult <- expression select context result
                pure $! L location (XExpr (ExpandedThingTc original (HsLet ext rewrittenBinds rewrittenResult)))
            | otherwise -> enterExpansion select context
          where
            select = writtenUses (record : updateValues fields) visit
        OrigExpr source -> case expansionContext context source of
            Nothing -> skip
            Just inner -> enterExpansion visit inner
        OrigStmt{} -> enterExpansion visit context
        OrigPat{} -> skip
      where
        fromWritten :: HsExpr GhcRn -> TcM (LHsExpr GhcTc)
        fromWritten written = enterExpansion (writtenUses written visit) context
        enterExpansion action inner = rebuilt ((\(L _ rewritten) -> XExpr (ExpandedThingTc original rewritten)) <$!> expression action inner (L location expanded))
    ConstructorUse{} -> visitIdentifierOr skip
    Enclosing inner enclose -> rebuilt (enclose <$!> expression visit context inner)
    Unentered reason -> node <$ visitSkipped visit reason (getLocA node)
    Named shape -> treated visit (getLocA node) shape node skip
    Around shape inner enclose -> treated visit (getLocA node) shape node (rebuilt (enclose <$!> expression visit context inner))
  where
    skip :: TcM (LHsExpr GhcTc)
    skip = pure node

    -- GHC binds each record update argument in a generated function under the enclosing source declaration.
    updateBinding :: Visitor -> LHsBind GhcTc -> TcM (LHsBind GhcTc)
    updateBinding select = located $ \bind -> case bind of
        XHsBindsLR abstraction -> (\rewritten -> XHsBindsLR abstraction{abs_binds = rewritten}) <$!> traverse (updateBinding select) (abs_binds abstraction)
        FunBind{fun_matches = matches} -> (\rewritten -> bind{fun_matches = rewritten}) <$!> matchGroup select context matches
        PatBind{} -> pure bind
        PatSynBind{} -> pure bind
        VarBind{} -> pure bind

    recordFields :: HsRecordBinds GhcTc -> TcM (HsRecordBinds GhcTc)
    recordFields fields = do
        let (written, implicit) = case rec_dotdot fields of
                Nothing -> (rec_flds fields, [])
                Just count -> splitAt (unRecFieldsDotDot (unLoc count)) (rec_flds fields)
            field :: HsRecField GhcTc (LHsExpr GhcTc) -> TcM (HsRecField GhcTc (LHsExpr GhcTc))
            field bindingField
                | hfbPun bindingField = pure bindingField
                | otherwise = traverse (expression visit context) bindingField
        rewritten <- traverse (located field) written
        pure fields{rec_flds = rewritten <> implicit}

    rebuilt :: TcM (HsExpr GhcTc) -> TcM (LHsExpr GhcTc)
    rebuilt rewritten = L location <$!> rewritten

    tupleArgument :: HsTupArg GhcTc -> TcM (HsTupArg GhcTc)
    tupleArgument argument = case argument of
        Present extension element -> Present extension <$!> expression visit context element
        Missing{} -> pure argument

    sequenceTerms :: ArithSeqInfo GhcTc -> TcM (ArithSeqInfo GhcTc)
    sequenceTerms terms = case terms of
        From start -> From <$!> term start
        FromThen start next -> FromThen <$!> term start <*> term next
        FromTo start end -> FromTo <$!> term start <*> term end
        FromThenTo start next end -> FromThenTo <$!> term start <*> term next <*> term end
      where
        term = expression visit context

    visitIdentifierOr :: TcM (LHsExpr GhcTc) -> TcM (LHsExpr GhcTc)
    visitIdentifierOr descend = case usedIdentifier node of
        Nothing -> descend
        Just (site, wrapper, identifier) ->
            visitIdentifier
                visit
                Occurrence
                    { occurrenceNode = node
                    , occurrenceNameSpan = site
                    , occurrenceWrapper = wrapper
                    , occurrenceName = identifier
                    , occurrencePatternInput = contextPatternInput context
                    , occurrenceDeclarations = contextDeclarations context
                    , occurrenceLiteral = lookup site (toList (contextLiteral context))
                    , occurrenceBooleanFixityConflict = site `elem` contextBooleanFixityConflicts context
                    , occurrenceRightSectionOperator = contextSectionOperator context == Just site
                    }

-- | The node as the treatment of its shape leaves it, where the action enters the node and the span gives its region.
treated :: Visitor -> SrcSpan -> Shape -> node -> TcM node -> TcM node
treated visit site shape node enter = case treatment shape of
    Enter -> enter
    PassOver -> pure node
    Skip reason -> node <$ visitSkipped visit reason site

-- | Visit only identifiers present at the same position in the written expression.
writtenUses :: (Data source) => source -> Visitor -> Visitor
writtenUses source visit = visit{visitIdentifier = select, visitCondition = selectCondition}
  where
    names = Set.fromList (uses source)
    select occurrence
        | RealSrcSpan site _ <- occurrenceNameSpan occurrence
        , (site, occurrenceName occurrence) `Set.member` names =
            visitIdentifier visit occurrence
        | otherwise = pure (occurrenceNode occurrence)
    selectCondition path coverage form node rewritten
        | RealSrcSpan site _ <- getLocA node, Set.member site written = visitCondition visit path coverage form node rewritten
        | otherwise = pure rewritten
    written = Set.fromList (locations source)
    locations :: (Data a) => a -> [RealSrcSpan]
    locations node =
        [site | Just writtenNode <- [cast node :: Maybe (LHsExpr GhcRn)], RealSrcSpan site _ <- [getLocA writtenNode]]
            <> concat (gmapQ locations node)
    uses :: (Data a) => a -> [(RealSrcSpan, Name)]
    uses node = case cast node :: Maybe (LHsExpr GhcRn) of
        Just expr@(L _ (HsVar _ (L _ occurrence))) | RealSrcSpan site _ <- getLocA expr -> [(site, writtenName occurrence)]
        Just (L _ (RecordCon _ constructor fields))
            | RealSrcSpan site _ <- getLocA constructor ->
                (site, writtenName (unLoc constructor)) : uses fields
        _ -> concat (gmapQ uses node)

-- | A pun's name belongs to the field label in a source patch.
updateValues :: LHsRecUpdFields GhcRn -> [LHsExpr GhcRn]
updateValues fields = case fields of
    RegularRecUpdFields _ updates -> explicit updates
    OverloadedRecUpdFields _ updates -> explicit updates
  where
    explicit :: [GenLocated l (HsFieldBind lhs (LHsExpr GhcRn))] -> [LHsExpr GhcRn]
    explicit updates = [hfbRHS field | L _ field <- updates, not (hfbPun field)]

{- | The context in which the traversal enters the expansion of an infix operator or a section, and nothing for the expansion of any other form.
The operator of a right section is the use whose span equals the span of the operator in the original section.
-}
expansionContext :: Context -> HsExpr GhcRn -> Maybe Context
expansionContext context source = case renamedForm source of
    InfixApplication fixity left operator right -> infixContext (Just fixity) Nothing operator [(LeftOperand, left), (RightOperand, right)]
    LeftSection left operator -> infixContext Nothing Nothing operator [(LeftOperand, left)]
    RightSection operator right -> infixContext Nothing (Just (getLocA operator)) operator [(RightOperand, right)]
    NotInfix -> Nothing
  where
    infixContext :: Maybe Fixity -> Maybe SrcSpan -> LHsExpr GhcRn -> [(OperandSide, LHsExpr GhcRn)] -> Maybe Context
    infixContext fixity section operator operands =
        Just
            context
                { contextSectionOperator = section
                , contextBooleanFixityConflicts = concatMap (booleanFixityConflicts fixity (getLocA operator)) operands <> contextBooleanFixityConflicts context
                , contextLiteral = (getLocA operator,) <$> foldr ((<|>) . renamedLiteral . snd) Nothing (reverse operands)
                }

type OperandSide :: Type
data OperandSide = LeftOperand | RightOperand

-- | For each adjacent pair, find the endpoints where a Boolean replacement would change the parse.
booleanFixityConflicts :: Maybe Fixity -> SrcSpan -> (OperandSide, LHsExpr GhcRn) -> [SrcSpan]
booleanFixityConflicts parentFixity parent (side, L _ (OpApp childFixity _ child _)) = case parentFixity of
    Nothing -> [parent, getLocA child]
    Just fixity ->
        [parent | not (all (`keepsGrouping` childFixity) booleanFixities)]
            <> [getLocA child | not (all (keepsGrouping fixity) booleanFixities)]
  where
    booleanFixities = [mkFixity 3 InfixR, mkFixity 2 InfixR]
    keepsGrouping outer inner = case side of
        LeftOperand -> compareFixity inner outer == (False, False)
        RightOperand -> compareFixity outer inner == (False, True)
booleanFixityConflicts _ _ _ = []

type Literal :: Type
data Literal = Character Char | Numeric String

{- | Associate a direct argument with the identifier at the head of a unary or binary application.
The outer application supplies the right operand before the inner application visits the left.
-}
applicationContext :: Context -> LHsExpr GhcTc -> LHsExpr GhcTc -> Context
applicationContext context functionNode argument
    | Just value <- typedLiteral argument
    , Just (site, _, _) <- usedIdentifier operator
    , fmap fst (contextLiteral context) /= Just site =
        context{contextLiteral = Just (site, value)}
    | otherwise = context
  where
    operator = case unparenthesized functionNode of
        L _ (HsApp _ applied _) -> unparenthesized applied
        direct -> direct
    unparenthesized :: LHsExpr GhcTc -> LHsExpr GhcTc
    unparenthesized (L _ (HsPar _ inner)) = unparenthesized inner
    unparenthesized node = node

renamedLiteral :: LHsExpr GhcRn -> Maybe Literal
renamedLiteral = literal (\(OverLitRn rebound _) -> not rebound) standardNegation
  where
    standardNegation :: SyntaxExprRn -> Bool
    standardNegation (SyntaxExprRn (HsVar _ (L _ written))) = writtenName written == negateName
    standardNegation _ = False

typedLiteral :: LHsExpr GhcTc -> Maybe Literal
typedLiteral = literal (\(OverLitTc rebound _ _) -> not rebound) standardNegation
  where
    standardNegation :: SyntaxExprTc -> Bool
    standardNegation SyntaxExprTc{syn_expr = negation}
        | Just (_, _, identifier) <- usedIdentifier (noLocA negation) = identifier == negateName
    standardNegation _ = False

-- | Read a literal whose conversion and any unary negation have their Prelude meanings.
literal :: forall pass. (XOverLit (GhcPass pass) -> Bool) -> (SyntaxExpr (GhcPass pass) -> Bool) -> LHsExpr (GhcPass pass) -> Maybe Literal
literal standardConversion standardNegation = operand
  where
    operand :: LHsExpr (GhcPass pass) -> Maybe Literal
    operand (L _ expr) = case expr of
        HsLit _ (HsChar _ value) -> Just (Character value)
        HsOverLit _ (OverLit conversion value) | standardConversion conversion -> case value of
            HsIntegral n -> Just (Numeric (show (il_value n)))
            HsFractional n | SourceText spelling <- fl_text n, let digits = unpackFS spelling, all (`elem` ("0123456789.eE+-" :: String)) digits -> Just (Numeric digits)
            _ -> Nothing
        HsPar _ inner -> operand inner
        ExprWithTySig _ inner _ -> operand inner
        NegApp _ inner negation | standardNegation negation -> case operand inner of
            Just (Numeric ('-' : digits)) -> Just (Numeric digits)
            Just (Numeric digits) -> Just (Numeric ('-' : digits))
            _ -> Nothing
        _ -> Nothing

-- | A closed operand for a comparison at equality, using the compiler's operand type.
boundaryOperand :: Occurrence -> Maybe Text
boundaryOperand occurrence = do
    value <- occurrenceLiteral occurrence
    (_, _, operandType, _) <- splitFunTy_maybe (hsExprType (unLoc (occurrenceNode occurrence)))
    case value of
        Character c | eqType operandType charTy -> Just (Text.pack (if isControl c then "'\\" <> pad (show (ord c)) <> "'" else show c))
        Numeric digits -> do
            name <- lookup True [(eqType operandType builtin, label) | (builtin, label) <- [(intTy, "Int"), (integerTy, "Integer"), (wordTy, "Word"), (floatTy, "Float"), (doubleTy, "Double")]]
            Just (Text.pack ("(" <> digits <> " :: " <> name <> ")"))
        _ -> Nothing
  where
    pad digits = replicate (3 - length digits) '0' <> digits

-- | Recover the name's span and the instantiation that turns the identifier into the typed function.
usedIdentifier :: LHsExpr GhcTc -> Maybe (SrcSpan, HsWrapper, Name)
usedIdentifier node@(L location body) = case typedForm body of
    Variable identifier -> Just (getLocA node, idHsWrapper, varName identifier)
    Wrapped wrapper inner -> applied wrapper (L location inner)
    Expansion{} -> Nothing
    ConstructorUse (RealDataCon constructor) [] [] -> Just (getLocA node, idHsWrapper, getName constructor)
    ConstructorUse{} -> Nothing
    TypeApplication argument functionNode _ -> applied (WpTyApp argument) functionNode
    Parenthesized _ inner -> usedIdentifier inner
    RecordConstruction (XExpr (ConLikeTc (RealDataCon constructor) [] [])) name _ -> Just (getLocA name, idHsWrapper, getName constructor)
    RecordConstruction{} -> Nothing
    Inert -> Nothing
    Lambda{} -> Nothing
    Application{} -> Nothing
    Tuple{} -> Nothing
    Case{} -> Nothing
    Conditional{} -> Nothing
    MultiWayIf{} -> Nothing
    Let{} -> Nothing
    Do{} -> Nothing
    List{} -> Nothing
    Signature{} -> Nothing
    Sequence{} -> Nothing
    Enclosing{} -> Nothing
    Unentered{} -> Nothing
    Named{} -> Nothing
    Around{} -> Nothing
  where
    applied outer inner = do
        (site, nested, identifier) <- usedIdentifier inner
        pure (site, outer <.> nested, identifier)

-- | Rewrites the value of a located node and keeps its location.
located :: (a -> TcM a) -> GenLocated l a -> TcM (GenLocated l a)
located rewrite (L location value) = L location <$!> rewrite value
