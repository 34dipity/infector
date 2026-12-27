{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Project a typed Boolean expression before instrumentation and specialize its actual switches together.
module Infector.Ghc.BooleanRegion (Region, booleanRegion, sourceRegion, regionInputs, conditionPairs, scalarEvidence, guardedTree, proofEnvironment, ruleScope) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Char (ord)
import Data.Data (Data, cast, gmapQ)
import Data.Foldable (foldrM, toList)
import Data.Kind (Type)
import Data.List (tails)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Builtin.Names (fromIntegerName, gHC_CLASSES, gHC_INTERNAL_BASE, gHC_INTERNAL_NUM, gHC_INTERNAL_NUM_INTEGER, negateName)
import GHC.Builtin.Types (boolTy, charTy, falseDataCon, falseDataConId, intTy, integerTy, ordEQDataCon, ordGTDataCon, ordLTDataCon, trueDataCon, trueDataConId, unitDataConId, wordTy)
import GHC.Core (Expr (Var))
import GHC.Core.ConLike (ConLike (RealDataCon))
import GHC.Core.Predicate (getClassPredTys_maybe)
import GHC.Core.TyCo.Compare (eqType)
import GHC.Core.TyCo.Rep qualified as GHC
import GHC.Data.FastString (fsLit)
import GHC.Driver.DynFlags (DynFlags, targetPlatform, ways)
import GHC.Driver.Env (HscEnv (hsc_plugins), hsc_units)
import GHC.Driver.Plugins (Plugins (externalPlugins, loadedPlugins, staticPlugins))
import GHC.Driver.Session (GeneralFlag (Opt_EnableRewriteRules, Opt_Hpc, Opt_InsertBreakpoints), gopt)
import GHC.Hs (AbsBinds (abs_ev_vars), ExprLStmt, GRHS (GRHS), GhcTc, HsExpr (HsApp, HsCase, HsIf, HsLit, HsOverLit, HsPar, HsVar, NegApp, OpApp, XExpr), HsLit (HsChar, HsInt), HsOverLit (OverLit), HsThingRn (OrigExpr), LGRHS, LHsExpr, LMatch, MatchGroup (MG), OverLitTc (OverLitTc), StmtLR (BodyStmt), SyntaxExprTc (SyntaxExprTc), XXExprGhcTc (ConLikeTc, ExpandedThingTc))
import GHC.HsToCore.Utils (isTrueLHsExpr)
import GHC.Parser.Annotation (getLocA, noLocA)
import GHC.Platform (platformWordSizeInBytes)
import GHC.Platform.Ways (Way (WayProf), hasWay)
import GHC.Tc.Types (TcGblEnv (tcg_binds, tcg_ev_binds, tcg_imports, tcg_rules))
import GHC.Tc.Types.Evidence (EvBind (EvBind), EvTerm (EvExpr), HsWrapper (WpCompose, WpEvApp, WpEvLam, WpHole, WpTyApp), TcEvBinds (EvBinds))
import GHC.Types.Id (Id, idType)
import GHC.Types.Name (Name, getOccName, isInternalName, nameModule_maybe)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SourceText (IntegralLit (il_value))
import GHC.Types.SrcLoc (GenLocated (L), generatedSrcSpan, unLoc)
import GHC.Types.Var (varName)
import GHC.Unit.Info (PackageName (PackageName))
import GHC.Unit.Module.Deps (ImportAvails (imp_mods, imp_orphs))
import GHC.Unit.State (lookupPackageName)
import GHC.Unit.Types (Module, ghcInternalUnit, moduleUnit, toUnitId, unitIdString)
import Infector.Ghc.ExpressionForm (TypedForm (Wrapped))
import Infector.Ghc.Switch (switchPosition)
import Infector.Ghc.Syntax (constructorArm, importedModules, integerLiteral, typedForm)
import Infector.Protocol.BooleanProof (ProofInput (LocatedProof, PeerProof), RuleScope (RuleScope), provesPair)
import Infector.Protocol.MutantIdentity (MutantId)
import Language.Haskell.Syntax.Extension (noExtField)

-- | Exclude compiler observers and modules that can supply nonstandard rewrite rules.
proofEnvironment :: DynFlags -> HscEnv -> TcGblEnv -> Bool
proofEnvironment flags compiler env =
    case ruleScope flags compiler env of
        Just (RuleScope disabled dependencies) -> disabled || dependencies == Just []
        Nothing -> False

-- | Every consuming interface attests the flags and imports that can affect an inlined edit.
ruleScope :: DynFlags -> HscEnv -> TcGblEnv -> Maybe RuleScope
ruleScope flags compiler env = do
    guard (not (any (`gopt` flags) [Opt_Hpc, Opt_InsertBreakpoints] || hasWay (ways flags) WayProf))
    guard (length (staticPlugins plugins) + length (externalPlugins plugins) + length (loadedPlugins plugins) == 1)
    let units = Set.toAscList (Set.fromList [Text.pack (unitIdString (toUnitId (moduleUnit m))) | m <- importedModules (imp_mods imports) <> imp_orphs imports, not (standardModule m)])
    pure (RuleScope (not (gopt Opt_EnableRewriteRules flags)) (if null (tcg_rules env) then Just units else Nothing))
  where
    imports = tcg_imports env
    plugins = hsc_plugins compiler
    -- GHC 9.10 and 9.12 compile a few standard modules in @ghc-prim@ and @ghc-bignum@, which GHC 9.14 merged into @ghc-internal@ and @base@.
    standardUnits = mapMaybe (lookupPackageName (hsc_units compiler) . PackageName . fsLit) ["base", "ghc-prim", "ghc-bignum"]
    standardModule m = moduleUnit m == ghcInternalUnit || toUnitId (moduleUnit m) `elem` standardUnits

type Atom :: Type
data Atom = Symbol Char | Constant Integer | Local Name | Switch MutantId (Maybe Int) | Unsupported
    deriving stock (Eq)

-- | A bounded source term and the slots of its free GHC identifiers.
type Region :: Type
data Region = Region Projection Text (Map Name Char) Text

type Projection :: Type
type Projection = Map Name MutantId -> Maybe MutantId -> LHsExpr GhcTc -> [Atom]

-- | Match only dictionary aliases bound by the typechecker to a concrete instance.
sourceRegion :: ScalarEvidence -> LHsExpr GhcTc -> Maybe Region
sourceRegion evidence@(ScalarEvidence aliases _) = recognize
  where
    -- The traversal never inserts switches inside a literal.
    recognize (L _ HsOverLit{}) = Nothing
    recognize (L _ HsLit{}) = Nothing
    recognize expression =
        booleanRegion expression
            <|> region "#" ['x'] (projectInteger aliases) expression
            <|> (branches expression >> region "%" ['0' .. '7'] (projectPath evidence) expression)
            <|> (orderingBranches expression >> region "%" ['0' .. '7'] (projectPath evidence) expression)
            <|> region "%" ['0' .. '7'] (conditionProjection evidence) expression
            <|> region "~" ['0' .. '7'] (projectTyped evidence) expression
            <|> (branches expression >> region "@" ['0' .. '7'] projectBranches expression)

-- | Recognize a source region before inserting any switches.
booleanRegion :: LHsExpr GhcTc -> Maybe Region
booleanRegion = region "" ['0' .. '7'] project

region :: Text -> [Char] -> Projection -> LHsExpr GhcTc -> Maybe Region
region prefix alphabet projection expression = do
    let atoms = projection Map.empty Nothing expression
    guard (length (take 65 atoms) <= 64 && Unsupported `notElem` atoms)
    let names = Set.toAscList (Set.fromList [name | Local name <- atoms])
        slots = Map.fromList (zip names alphabet)
    guard (length names <= length alphabet)
    original <- encode slots atoms
    guard (prefix /= "%" || original /= "u")
    pure (Region projection prefix slots original)

-- | Project the rewritten region with every guard for one mutant active at once.
regionInputs :: Map Name MutantId -> Region -> LHsExpr GhcTc -> [(MutantId, ProofInput)]
regionInputs guards (Region projection prefix slots original) rewritten
    | encode slots inactive == Just original = mapMaybe input (Set.toList identifiers)
    | otherwise = []
  where
    inactive = projection guards Nothing rewritten
    identifiers = Set.fromList [identifier | Switch identifier _ <- inactive]
    input identifier = do
        let active = projection guards (Just identifier) rewritten
        changed <- encode slots active
        sites <- sequence [position | Switch key position <- active, key == identifier]
        pure (identifier, LocatedProof sites (prefix <> original) (prefix <> changed))

encode :: Map Name Char -> [Atom] -> Maybe Text
encode slots atoms = do
    let tokens = [atom | atom <- atoms, case atom of Switch{} -> False; _ -> True]
    guard (length (take 65 tokens) <= 64)
    Text.concat <$> traverse token tokens
  where
    token (Symbol c) = Just (Text.singleton c)
    token (Constant n) | abs n < 2 ^ (256 :: Int) = Just ("[" <> Text.pack (show n) <> "]")
    token (Local name) = Text.singleton <$> Map.lookup name slots
    token _ = Nothing

-- | Follow the selected function head before applying the original operands.
application :: Map Name MutantId -> Maybe MutantId -> ([LHsExpr GhcTc] -> HsExpr GhcTc -> [Atom]) -> LHsExpr GhcTc -> [Atom]
application guards active form = spine [] . unLoc
  where
    spine :: [LHsExpr GhcTc] -> HsExpr GhcTc -> [Atom]
    spine args syntax = case syntax of
        HsPar _ inner -> spine args (unLoc inner)
        HsApp _ fn arg -> spine (arg : args) (unLoc fn)
        XExpr (ExpandedThingTc (OrigExpr OpApp{}) expanded) -> spine args expanded
        HsIf _ predicate yes no
            | HsVar _ binder <- unLoc predicate
            , Just key <- Map.lookup (varName (unLoc binder)) guards ->
                Switch key (switchPosition (getLocA binder)) : spine args (unLoc (if Just key == active then yes else no))
        _ -> form args syntax

project :: Projection
project guards active = argument
  where
    argument = application guards active form
    form args syntax = case syntax of
        HsIf _ predicate yes no | null args -> Symbol '?' : concatMap argument [predicate, yes, no]
        XExpr _
            | Wrapped (WpTyApp ty) (HsVar _ binder) <- typedForm syntax, [arg] <- args, getLocA binder == generatedSrcSpan, eqType ty boolTy, standard gHC_INTERNAL_BASE "id" (varName (unLoc binder)) -> argument arg
        HsVar _ binder ->
            let identifier = unLoc binder
                name = varName identifier
             in case args of
                    [left, right]
                        | standard gHC_CLASSES "&&" name -> Symbol '&' : argument left <> argument right
                        | standard gHC_CLASSES "||" name -> Symbol '|' : argument left <> argument right
                    [arg] | standard gHC_CLASSES "not" name -> Symbol '!' : argument arg
                    []
                        | identifier == trueDataConId -> [Symbol 't']
                        | identifier == falseDataConId -> [Symbol 'f']
                        | isInternalName name && eqType (idType identifier) boolTy -> [Local name]
                    _ -> [Unsupported]
        XExpr (ConLikeTc (RealDataCon constructor) [] [])
            | null args, constructor == trueDataCon -> [Symbol 't']
            | null args, constructor == falseDataCon -> [Symbol 'f']
        _ -> [Unsupported]

standard :: Module -> String -> Name -> Bool
standard defining spelling name = nameModule_maybe name == Just defining && occNameString (getOccName name) == spelling

-- | Only exhaustive, unguarded matches on the two actual Bool constructors select a branch.
branches :: LHsExpr GhcTc -> Maybe (LHsExpr GhcTc, LHsExpr GhcTc, LHsExpr GhcTc)
branches expression = case unLoc expression of
    HsPar _ inner -> branches inner
    HsIf _ p yes no -> Just (p, yes, no)
    HsCase _ p (MG _ (L _ [first, second])) -> do
        (a, left) <- alternative first
        (b, right) <- alternative second
        guard (a /= b)
        pure (if a then (p, left, right) else (p, right, left))
    _ -> Nothing
  where
    alternative :: LMatch GhcTc (LHsExpr GhcTc) -> Maybe (Bool, LHsExpr GhcTc)
    alternative arm = do
        (constructor, rhs) <- constructorArm arm
        (,rhs) <$> lookup constructor [(trueDataCon, True), (falseDataCon, False)]

projectBranches :: Projection
projectBranches guards active = walk
  where
    walk expression
        | Just (p, yes, no) <- branches expression
        , let predicate = project guards active p
        , validPredicate predicate =
            Symbol '?' : predicate <> walk yes <> walk no
        | otherwise =
            let sites = markers expression
                changed = or [Just key == active | Switch key _ <- sites]
             in Symbol (if changed then 'v' else 'u') : sites
    validPredicate atoms = length (take 65 tokens) <= 64 && Unsupported `notElem` tokens
      where
        tokens = [atom | atom <- atoms, case atom of Switch{} -> False; _ -> True]
    markers :: (Data a) => a -> [Atom]
    markers = switchMarkers guards

projectInteger :: Map Name Name -> Projection
projectInteger aliases guards active = argument
  where
    argument = application guards active form
    form args syntax = case (args, syntax) of
        ([left, right], _)
            | Just name <- method syntax
            , Just defining <- nameModule_maybe name
            , Just symbol <- lookup (defining, occNameString (getOccName name)) operators ->
                Symbol symbol : argument left <> argument right
        ([], HsVar _ (L _ identifier))
            | isInternalName (varName identifier), eqType (idType identifier) integerTy -> [Local (varName identifier)]
        ([], HsOverLit _ (OverLit (OverLitTc False witness ty) _))
            | eqType ty integerTy -> literal witness
        ([], _) | Just (n, ty) <- integerLiteral syntax, eqType ty integerTy -> [Constant n]
        ([], NegApp _ inner (SyntaxExprTc negateExpression [WpHole] WpHole))
            | method negateExpression == Just negateName -> Symbol '-' : Constant 0 : argument inner
        _ -> [Unsupported]
    literal :: HsExpr GhcTc -> [Atom]
    literal (HsApp _ conversion value)
        | method (unLoc conversion) == Just fromIntegerName
        , Just (n, ty) <- integerLiteral (unLoc value)
        , eqType ty integerTy =
            [Constant n]
    literal expression
        | Just (n, ty) <- integerLiteral expression
        , eqType ty integerTy =
            [Constant n]
    literal _ = [Unsupported]
    method :: HsExpr GhcTc -> Maybe Name
    method expression
        | Wrapped (WpCompose (WpEvApp (EvExpr (Var evidence))) (WpTyApp ty)) (HsVar _ binder) <- typedForm expression
        , eqType ty integerTy
        , let name = varName (unLoc binder)
        , Just dictionary <- resolve Set.empty (varName evidence)
        , (nameModule_maybe name == Just gHC_INTERNAL_NUM && standard gHC_INTERNAL_NUM "$fNumInteger" dictionary)
            || (nameModule_maybe name == Just gHC_CLASSES && standard gHC_INTERNAL_NUM_INTEGER "$fOrdInteger" dictionary) =
            Just name
    method _ = Nothing
    resolve visited name
        | name `Set.member` visited = Nothing
        | Just next <- Map.lookup name aliases = resolve (Set.insert name visited) next
        | otherwise = Just name
    operators :: [((Module, String), Char)]
    operators = [((gHC_INTERNAL_NUM, "+"), '+'), ((gHC_INTERNAL_NUM, "-"), '-'), ((gHC_CLASSES, "<"), '<'), ((gHC_CLASSES, "<="), 'l'), ((gHC_CLASSES, ">"), '>'), ((gHC_CLASSES, ">="), 'g')]

type ScalarEvidence :: Type
data ScalarEvidence = ScalarEvidence (Map Name Name) Integer

-- | Collect zonked evidence even when the generic syntax traversal treats its binding bag as opaque.
scalarEvidence :: DynFlags -> TcGblEnv -> ScalarEvidence
scalarEvidence flags env = ScalarEvidence (Map.mapMaybe id (Map.fromListWith agree bindings)) modulus
  where
    modulus :: Integer
    modulus = 2 ^ (8 * platformWordSizeInBytes (targetPlatform flags))
    bindings = map evidence (toList (tcg_ev_binds env)) <> collect (tcg_binds env)
    agree :: Maybe Name -> Maybe Name -> Maybe Name
    agree left right = if left == right then left else Nothing
    evidence :: EvBind -> (Name, Maybe Name)
    evidence (EvBind lhs term _) = (varName lhs, case term of EvExpr (Var rhs) -> Just (varName rhs); _ -> Nothing)
    collect :: (Data a) => a -> [(Name, Maybe Name)]
    collect node
        | Just wrapper <- cast node, abstractsScalar wrapper = []
        | Just binds <- cast node, any scalarDictionary (abs_ev_vars binds) = []
        | Just binds <- cast node = localEvidence binds
        | Just binding <- cast node = [evidence binding]
        | Just _ <- cast node :: Maybe Id = []
        | Just _ <- cast node :: Maybe GHC.Type = []
        | Just _ <- cast node :: Maybe Name = []
        | otherwise = concat (gmapQ collect node)

    -- Constant dictionary solving can select a global instance inside a caller-supplied constraint.
    abstractsScalar (WpCompose outer inner) = abstractsScalar outer || abstractsScalar inner
    abstractsScalar (WpEvLam binder) = scalarDictionary binder
    abstractsScalar _ = False
    scalarDictionary binder = case getClassPredTys_maybe (idType binder) of
        Just (_, [ty]) -> any (eqType ty) [intTy, wordTy, charTy, integerTy]
        _ -> False

    localEvidence (EvBinds bindings') = map evidence (toList bindings')
    localEvidence _ = []

switchMarkers :: (Data a) => Map Name MutantId -> a -> [Atom]
switchMarkers guards node
    | Map.null guards = []
    | Just (HsVar _ binder) <- cast node :: Maybe (HsExpr GhcTc) =
        [Switch key (switchPosition (getLocA binder)) | Just key <- [Map.lookup (varName (unLoc binder)) guards]]
    | Just _ <- cast node :: Maybe Id = []
    | otherwise = concat (gmapQ (switchMarkers guards) node)

{- | Project the alternatives onto nested conditions that end at the failure of the last guard.
A failure that a run can reach leaves the alternatives, so it takes an expression that no notation reads as a result.
When the last guard always succeeds, its failure branch is unreachable.
Using @False@ for that branch preserves the proofs for the list.
-}
guardedTree :: NonEmpty (LGRHS GhcTc (LHsExpr GhcTc)) -> Maybe (LHsExpr GhcTc)
guardedTree (_ :| []) = Nothing
guardedTree alternatives = foldrM alternative (variable (if holds (NonEmpty.last alternatives) then falseDataConId else unitDataConId)) alternatives
  where
    holds :: LGRHS GhcTc (LHsExpr GhcTc) -> Bool
    holds (L _ (GRHS _ stmts _)) = all (maybe False (isJust . isTrueLHsExpr) . condition) stmts
    variable :: Id -> LHsExpr GhcTc
    variable = noLocA . HsVar noExtField . noLocA
    alternative :: LGRHS GhcTc (LHsExpr GhcTc) -> LHsExpr GhcTc -> Maybe (LHsExpr GhcTc)
    alternative (L _ (GRHS _ stmts body)) fallback = do
        conditions <- traverse condition stmts
        pure $ case conditions of
            [] -> body
            first : rest -> noLocA (HsIf noExtField (foldl conjunction first rest) body fallback)
    condition :: ExprLStmt GhcTc -> Maybe (LHsExpr GhcTc)
    condition (L _ (BodyStmt _ test _ _)) = Just test
    condition _ = Nothing
    conjunction :: LHsExpr GhcTc -> LHsExpr GhcTc -> LHsExpr GhcTc
    conjunction l r = noLocA (HsIf noExtField l r (variable falseDataConId))

projectPath :: ScalarEvidence -> Projection
projectPath evidence guards active = walk
  where
    typed = projectTyped evidence guards active
    walk node
        | Just (p, yes, no) <- branches node
        , let test = typed p
        , supported test =
            Symbol '?' : test <> walk yes <> walk no
        | Just (p, lt, eq, gt) <- orderingBranches node
        , let test = typed p
        , supported test =
            Symbol 'C' : test <> walk lt <> walk eq <> walk gt
        | let test = typed node, predicateResult test, supported test = Symbol 'P' : test
        | otherwise =
            let sites = switchMarkers guards node
             in Symbol (if or [Just key == active | Switch key _ <- sites] then 'v' else 'u') : sites
    supported xs = length tokens <= 64 && Unsupported `notElem` tokens
      where
        tokens = take 65 [atom | atom <- xs, case atom of Switch{} -> False; _ -> True]

orderingBranches :: LHsExpr GhcTc -> Maybe (LHsExpr GhcTc, LHsExpr GhcTc, LHsExpr GhcTc, LHsExpr GhcTc)
orderingBranches (L _ (HsCase _ p (MG _ (L _ alternatives)))) | length alternatives == 3 = do
    arms <- traverse constructorArm alternatives
    (p,,,) <$> lookup ordLTDataCon arms <*> lookup ordEQDataCon arms <*> lookup ordGTDataCon arms
orderingBranches _ = Nothing

-- | Compare two independent activations in a condition including its outer negation switch.
conditionPairs :: ScalarEvidence -> Map Name MutantId -> LHsExpr GhcTc -> LHsExpr GhcTc -> [(MutantId, ProofInput)]
conditionPairs evidence guards before after = do
    original <- maybe [] pure (region "%" ['0' .. '7'] (conditionProjection evidence) before)
    (left, LocatedProof ls _ l) : rest <- tails (regionInputs guards original after)
    (right, LocatedProof rs _ r) <- rest
    let witness = PeerProof right ls rs l r
    guard (provesPair witness)
    pure (left, witness)

conditionProjection :: ScalarEvidence -> Projection
conditionProjection evidence names active node =
    let atoms = projectTyped evidence names active node
     in if predicateResult atoms then Symbol '?' : atoms <> [Symbol 'u', Symbol 'u'] else [Unsupported]

predicateResult :: [Atom] -> Bool
predicateResult (Switch{} : rest) = predicateResult rest
predicateResult (Symbol op : _) = op `elem` ("tf!&|<l>g=/" :: String)
predicateResult _ = False

-- | Admit only concrete compiler dictionaries for the standard scalar instances.
projectTyped :: ScalarEvidence -> Projection
projectTyped (ScalarEvidence aliases modulus) guards active = argument
  where
    argument = application guards active form
    form args syntax = case (args, syntax) of
        ([left, right], _) | Just symbol <- method syntax -> Symbol symbol : argument left <> argument right
        ([left, right], HsVar _ (L _ identifier))
            | standard gHC_CLASSES "&&" (varName identifier) -> Symbol '&' : argument left <> argument right
            | standard gHC_CLASSES "||" (varName identifier) -> Symbol '|' : argument left <> argument right
        ([x], HsVar _ (L _ identifier)) | standard gHC_CLASSES "not" (varName identifier) -> Symbol '!' : argument x
        ([x], XExpr _)
            | Wrapped (WpTyApp ty) (HsVar _ binder) <- typedForm syntax
            , getLocA binder == generatedSrcSpan
            , eqType ty boolTy
            , standard gHC_INTERNAL_BASE "id" (varName (unLoc binder)) ->
                argument x
        ([], HsVar _ (L _ identifier))
            | identifier == trueDataConId || standard gHC_INTERNAL_BASE "otherwise" name -> [Symbol 't']
            | identifier == falseDataConId -> [Symbol 'f']
            | isInternalName name && eqType ty boolTy -> [Symbol '/', Local name, Constant 0]
            | isInternalName name && any (eqType ty) [integerTy, intTy, wordTy, charTy] -> [Local name]
          where
            name = varName identifier
            ty = idType identifier
        ([], XExpr (ConLikeTc (RealDataCon constructor) [] []))
            | constructor == trueDataCon -> [Symbol 't']
            | constructor == falseDataCon -> [Symbol 'f']
        ([], HsIf _ p q (L _ (HsVar _ (L _ identifier)))) | identifier == falseDataConId -> Symbol '&' : argument p <> argument q
        ([], HsLit _ (HsChar _ c)) -> [Constant (toInteger (ord c))]
        ([], HsLit _ (HsInt _ n)) | abs (il_value n) < 2 ^ (256 :: Int) -> [Constant (machineInt (il_value n))]
        ([], HsOverLit _ (OverLit (OverLitTc False witness ty) _))
            | eqType ty intTy || eqType ty wordTy
            , HsApp _ conversion value <- witness
            , Wrapped (WpCompose (WpEvApp (EvExpr (Var ev))) (WpTyApp actual)) (HsVar _ binder) <- typedForm (unLoc conversion)
            , eqType actual ty
            , varName (unLoc binder) == fromIntegerName
            , Just dict <- resolve Set.empty (varName ev)
            , standard gHC_INTERNAL_NUM (if eqType ty intTy then "$fNumInt" else "$fNumWord") dict
            , Just (n, literalTy) <- integerLiteral (unLoc value)
            , eqType literalTy integerTy
            , abs n < 2 ^ (256 :: Int) ->
                [Constant (if eqType ty intTy then machineInt n else n `mod` modulus)]
        ([], HsOverLit{}) -> numeric syntax
        ([], HsLit{}) -> numeric syntax
        ([], NegApp{}) -> numeric syntax
        _ -> [Unsupported]
    machineInt n = (n + half) `mod` modulus - half
      where
        half = modulus `div` 2
    numeric syntax = projectInteger aliases guards active (noLocA syntax)
    method :: HsExpr GhcTc -> Maybe Char
    method expression
        | Wrapped (WpCompose (WpEvApp (EvExpr (Var ev))) (WpTyApp ty)) (HsVar _ binder) <- typedForm expression = do
            let name = varName (unLoc binder)
                string = occNameString (getOccName name)
            (cls, symbol) <- lookup string [("<", ("Ord", '<')), ("<=", ("Ord", 'l')), (">", ("Ord", '>')), (">=", ("Ord", 'g')), ("==", ("Eq", '=')), ("/=", ("Eq", '/')), ("compare", ("Ord", 'c')), ("+", ("Num", '+')), ("-", ("Num", '-'))]
            -- GHC names the module that defines the instances of Integer, which GHC 9.10 and 9.12 compile in ghc-bignum and GHC 9.14 in ghc-internal.
            (instanceType, defining) <- lookup True [(eqType ty t, (n, m)) | (t, n, m) <- [(integerTy, "Integer", gHC_INTERNAL_NUM_INTEGER), (intTy, "Int", gHC_CLASSES), (wordTy, "Word", gHC_CLASSES), (charTy, "Char", gHC_CLASSES)]]
            let arithmetic = cls == "Num"
            guard (not arithmetic || eqType ty integerTy)
            guard (standard (if arithmetic then gHC_INTERNAL_NUM else gHC_CLASSES) string name)
            dict <- resolve Set.empty (varName ev)
            guard (standard (if arithmetic then gHC_INTERNAL_NUM else defining) ("$f" <> cls <> instanceType) dict)
            pure symbol
    method _ = Nothing
    resolve visited name
        | Set.member name visited = Nothing
        | Just next <- Map.lookup name aliases = resolve (Set.insert name visited) next
        | otherwise = Just name
