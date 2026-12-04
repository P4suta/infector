{-# LANGUAGE OverloadedStrings #-}

{- | The operators that the plugin switches, given to it as a value.
The product's plugin takes 'productCatalog', and a test can give the plugin a catalog of its own.
-}
module Infector.Ghc.Catalog (
    Catalog (..),
    CatalogVariant (..),
    Method (..),
    productCatalog,
    arithmeticCatalog,
) where

import Data.Kind (Type)
import Data.Text (Text)
import GHC.Builtin.Names (gHC_CLASSES, gHC_INTERNAL_LIST, gHC_INTERNAL_NUM, gHC_INTERNAL_REAL)
import GHC.Unit.Types (Module, ghcInternalUnit, mkModule)
import Infector.Protocol.OperatorCatalog (OperatorFamily (Arithmetic, BooleanConnective, ComparisonBoundary, ComparisonNegation, FoldMonoid, IntegralDivision, ListSlice), OperatorSwap (swapOriginal, swapReplacement, swapVariant), familyName, familySwaps)
import Language.Haskell.Syntax.Module.Name (mkModuleName)

{- | One operator with the variants that the plugin embeds for it.
Each matching variant can switch the occurrence under its own mutant ID.
A variant's texts in the source and in a manifest are its methods' names, and a manifest's operator is the catalog's.
A method that resolves to nothing and an original that's no class method lie outside this unit, and no test pins what the plugin does with them.
-}
type Catalog :: Type
data Catalog = Catalog
    { catalogOperator :: Text
    -- ^ The operator's id, such as @arithmetic-operator@.
    , catalogVariants :: [CatalogVariant]
    }

{- | A variant that puts the replacement method in place of each use of the original method.
The switch keeps the occurrence's wrapper with its type arguments and its dictionaries, so the replacement receives the original's dictionary.
-}
type CatalogVariant :: Type
data CatalogVariant = CatalogVariant
    { variantId :: Text
    -- ^ The variant's name, such as @plus-to-minus@.
    , variantOriginal :: Method
    , variantReplacement :: Method
    }

-- | A class method by the module that defines it and its name, which is also its text in the source and in a manifest.
type Method :: Type
data Method = Method
    { methodModule :: Module
    , methodName :: Text
    }

-- | Arithmetic replacements: @arithmetic-operator@ with @plus-to-minus@ and @minus-to-plus@, between the methods @+@ and @-@ of @Num@.
arithmeticCatalog :: Catalog
arithmeticCatalog = catalogFor Arithmetic

productCatalog :: [Catalog]
productCatalog = map catalogFor [minBound .. maxBound]

catalogFor :: OperatorFamily -> Catalog
catalogFor family =
    Catalog (familyName family) [CatalogVariant (swapVariant entry) (method (swapOriginal entry)) (method (swapReplacement entry)) | entry <- familySwaps family]
  where
    method = Method definingModule
    definingModule = case family of
        Arithmetic -> gHC_INTERNAL_NUM
        ComparisonBoundary -> gHC_CLASSES
        ComparisonNegation -> gHC_CLASSES
        BooleanConnective -> gHC_CLASSES
        FoldMonoid -> mkModule ghcInternalUnit (mkModuleName "GHC.Internal.Data.Foldable")
        ListSlice -> gHC_INTERNAL_LIST
        IntegralDivision -> gHC_INTERNAL_REAL
