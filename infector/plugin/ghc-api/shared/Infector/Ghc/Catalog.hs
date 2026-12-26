{-# LANGUAGE OverloadedStrings #-}

{- | The operators that the plugin switches, given to it as a value.
The product's plugin takes 'productCatalog', and a test can give the plugin a catalog of its own.
-}
module Infector.Ghc.Catalog (
    Catalog (..),
    CatalogVariant (..),
    CatalogName (..),
    variable,
    productCatalog,
    arithmeticCatalog,
) where

import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.Builtin.Names (gHC_CLASSES, gHC_INTERNAL_ENUM, gHC_INTERNAL_LIST, gHC_INTERNAL_NUM, gHC_INTERNAL_REAL, gHC_TYPES)
import GHC.Core.DataCon (dataConName, isVanillaDataCon)
import GHC.Core.TyCon (TyCon, isEnumerationTyCon, tyConArity, tyConDataCons)
import GHC.Types.Name (getOccName, nameModule)
import GHC.Types.Name.Occurrence (OccName, isSymOcc, mkDataOcc, mkVarOcc)
import GHC.Unit.Types (Module, ghcInternalUnit, mkModule)
import Infector.Protocol.OperatorCatalog (OperatorFamily (Arithmetic, BooleanConnective, BooleanConstant, ComparisonBoundary, ComparisonNegation, ConditionNegation, EnumerationConstructor, Extremum, FoldMonoid, IntegralDivision, ListSlice), OperatorSwap (swapBinding, swapOriginal, swapReplacement, swapVariant), PreludeBinding (BooleanConstructor, BooleanFunction, BoundedMethod, EqMethod, FoldableFunction, IntegralMethod, ListFunction, NumMethod, OrdMethod), familyName, familySwaps)
import Language.Haskell.Syntax.Module.Name (mkModuleName)

{- | One operator with the variants that the plugin embeds for it.
Each matching variant can switch the occurrence under its own mutant ID.
The catalog supplies the defining module and namespace of both names.
-}
type Catalog :: Type
data Catalog = Catalog
    { catalogFamily :: OperatorFamily
    -- ^ The operator that decides which candidates the plugin looks for beside those of the variants.
    , catalogOperator :: Text
    -- ^ The operator's id in a manifest, such as @arithmetic-operator@.
    , catalogVariants :: [CatalogVariant]
    }

{- | A variant replaces each expression that resolves to the original name.
The switch keeps the occurrence's type arguments and dictionaries.
-}
type CatalogVariant :: Type
data CatalogVariant = CatalogVariant
    { variantId :: Text
    -- ^ The variant's name, such as @plus-to-minus@.
    , variantOriginal :: CatalogName
    , variantReplacement :: CatalogName
    }

-- | The namespace forms part of the occurrence name.
type CatalogName :: Type
data CatalogName = CatalogName
    { catalogModule :: Module
    , catalogOccurrence :: OccName
    }

-- | Identify a value by its defining module and occurrence name.
variable :: Module -> Text -> CatalogName
variable definingModule = CatalogName definingModule . mkVarOcc . Text.unpack

-- | Arithmetic replacements: @arithmetic-operator@ with @plus-to-minus@ and @minus-to-plus@, between the methods @+@ and @-@ of @Num@.
arithmeticCatalog :: Catalog
arithmeticCatalog = catalogFor Arithmetic

-- | Combine the built-in operators with constructor swaps from the module's declarations.
productCatalog :: [TyCon] -> [Catalog]
productCatalog declarations = map entry [minBound .. maxBound]
  where
    entry family = case family of
        EnumerationConstructor -> (catalogFor family){catalogVariants = alternatives}
        ConditionNegation -> catalogFor family
        Arithmetic -> catalogFor family
        ComparisonBoundary -> catalogFor family
        ComparisonNegation -> catalogFor family
        BooleanConnective -> catalogFor family
        FoldMonoid -> catalogFor family
        ListSlice -> catalogFor family
        IntegralDivision -> catalogFor family
        BooleanConstant -> catalogFor family
        Extremum -> catalogFor family
    alternatives =
        [ CatalogVariant "swap" (constructorName original) (constructorName replacement)
        | declaration <- declarations
        , tyConArity declaration == 0
        , isEnumerationTyCon declaration
        , [first, second] <- [tyConDataCons declaration]
        , all (\constructor -> isVanillaDataCon constructor && not (isSymOcc (getOccName constructor))) [first, second]
        , (original, replacement) <- [(first, second), (second, first)]
        ]
    constructorName constructor = CatalogName (nameModule (dataConName constructor)) (getOccName constructor)

catalogFor :: OperatorFamily -> Catalog
catalogFor family = Catalog family (familyName family) (map variant (familySwaps family))
  where
    variant entry =
        let name = bindingName (swapBinding entry)
         in CatalogVariant (swapVariant entry) (name (swapOriginal entry)) (name (swapReplacement entry))

    bindingName binding = case binding of
        NumMethod -> variable gHC_INTERNAL_NUM
        EqMethod -> variable gHC_CLASSES
        OrdMethod -> variable gHC_CLASSES
        BooleanFunction -> variable gHC_CLASSES
        FoldableFunction -> variable (mkModule ghcInternalUnit (mkModuleName "GHC.Internal.Data.Foldable"))
        ListFunction -> variable gHC_INTERNAL_LIST
        IntegralMethod -> variable gHC_INTERNAL_REAL
        BooleanConstructor -> CatalogName gHC_TYPES . mkDataOcc . Text.unpack
        BoundedMethod -> variable gHC_INTERNAL_ENUM
