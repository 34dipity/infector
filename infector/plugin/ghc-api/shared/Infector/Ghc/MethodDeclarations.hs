-- | The source declaration that encloses each written class or instance method.
module Infector.Ghc.MethodDeclarations (MethodDeclarations, methodDeclarations, methodParent) where

import Data.Foldable (toList)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Data.Strict qualified as Strict
import GHC.Hs (ClsInstDecl (cid_binds, cid_poly_ty), GhcPass, GhcRn, GhcTc, HsBindLR (FunBind, fun_matches), HsGroup (hs_tyclds), HsMatchContext (FunRhs, mc_fun), InstDecl (ClsInstD, cid_inst), Match (Match), MatchGroup (MG), NoGhcTc, TyClDecl (ClassDecl, tcdLName, tcdMeths), getLHsInstDeclHead, tyClGroupInstDecls, tyClGroupTyClDecls)
import GHC.Parser.Annotation (getLocA)
import GHC.Types.Name (Name, getOccName)
import GHC.Types.Name.Occurrence (occNameString)
import GHC.Types.SrcLoc (BufSpan, GenLocated (L), RealSrcSpan, SrcSpan (RealSrcSpan), unLoc)
import GHC.Utils.Outputable (SDocContext, ppr, showSDocOneLine)

type MethodDeclarations :: Type
type MethodDeclarations = Map (RealSrcSpan, Strict.Maybe BufSpan, Name) Text

methodDeclarations :: SDocContext -> HsGroup GhcRn -> MethodDeclarations
methodDeclarations context group =
    Map.fromList
        [ (key, parent)
        | (parent, binds) <- classes <> instances
        , L _ FunBind{fun_matches = matches} <- toList binds
        , Just key <- [methodKey matches]
        ]
  where
    groups = hs_tyclds group
    classes =
        [ (Text.pack ("class " <> occNameString (getOccName (unLoc name))), methods)
        | L _ ClassDecl{tcdLName = name, tcdMeths = methods} <- tyClGroupTyClDecls groups
        ]
    instances =
        [ (Text.pack ("instance " <> showSDocOneLine context (ppr (getLHsInstDeclHead (cid_poly_ty declaration)))), cid_binds declaration)
        | L _ ClsInstD{cid_inst = declaration} <- tyClGroupInstDecls groups
        ]

methodParent :: MethodDeclarations -> MatchGroup GhcTc body -> Maybe Text
methodParent methods matches = methodKey matches >>= (`Map.lookup` methods)

-- | GHC retains the renamed method selector on the equation when it replaces the binding's identifier.
methodKey :: (NoGhcTc (GhcPass p) ~ GhcRn) => MatchGroup (GhcPass p) body -> Maybe (RealSrcSpan, Strict.Maybe BufSpan, Name)
methodKey (MG _ (L _ (L _ (Match _ FunRhs{mc_fun = name} _ _) : _)))
    | RealSrcSpan site buffer <- getLocA name = Just (site, buffer, unLoc name)
methodKey _ = Nothing
