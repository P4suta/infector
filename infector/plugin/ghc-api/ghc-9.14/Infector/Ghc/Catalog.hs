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
import GHC.Builtin.Names (gHC_CLASSES, gHC_INTERNAL_LIST, gHC_INTERNAL_NUM, gHC_INTERNAL_REAL, gHC_TYPES)
import GHC.Types.Name.Occurrence (OccName, mkDataOcc, mkVarOcc)
import GHC.Unit.Types (Module, ghcInternalUnit, mkModule)
import Infector.Protocol.OperatorCatalog (OperatorFamily (Arithmetic, BooleanConnective, BooleanConstant, ComparisonBoundary, ComparisonNegation, FoldMonoid, IntegralDivision, ListSlice), OperatorSwap (swapOriginal, swapReplacement, swapVariant), familyName, familySwaps)
import Language.Haskell.Syntax.Module.Name (mkModuleName)

{- | One operator with the variants that the plugin embeds for it.
Each matching variant can switch the occurrence under its own mutant ID.
The catalog supplies the defining module and namespace of both names.
-}
type Catalog :: Type
data Catalog = Catalog
    { catalogOperator :: Text
    -- ^ The operator's id, such as @arithmetic-operator@.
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

variable :: Module -> Text -> CatalogName
variable definingModule = CatalogName definingModule . mkVarOcc . Text.unpack

-- | Arithmetic replacements: @arithmetic-operator@ with @plus-to-minus@ and @minus-to-plus@, between the methods @+@ and @-@ of @Num@.
arithmeticCatalog :: Catalog
arithmeticCatalog = catalogFor Arithmetic

productCatalog :: [Catalog]
productCatalog = map catalogFor [minBound .. maxBound]

catalogFor :: OperatorFamily -> Catalog
catalogFor family =
    Catalog (familyName family) [CatalogVariant (swapVariant entry) (name (swapOriginal entry)) (name (swapReplacement entry)) | entry <- familySwaps family]
  where
    name = case family of
        Arithmetic -> variable gHC_INTERNAL_NUM
        ComparisonBoundary -> variable gHC_CLASSES
        ComparisonNegation -> variable gHC_CLASSES
        BooleanConnective -> variable gHC_CLASSES
        FoldMonoid -> variable (mkModule ghcInternalUnit (mkModuleName "GHC.Internal.Data.Foldable"))
        ListSlice -> variable gHC_INTERNAL_LIST
        IntegralDivision -> variable gHC_INTERNAL_REAL
        BooleanConstant -> CatalogName gHC_TYPES . mkDataOcc . Text.unpack
