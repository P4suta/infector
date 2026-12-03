{-# LANGUAGE OverloadedStrings #-}

{- | The operators that the plugin switches, given to it as a value.
The product's plugin takes 'productCatalog', and a test can give the plugin a catalog of its own.
-}
module Infector.Ghc.Catalog (
    Catalog (..),
    CatalogVariant (..),
    Method (..),
    productCatalog,
) where

import Data.Kind (Type)
import Data.Text (Text)
import GHC.Builtin.Names (gHC_INTERNAL_NUM)
import GHC.Unit.Types (Module)

{- | One operator with the variants that the plugin embeds for it.
When two variants share an original method, the first in the list applies, so one occurrence gets at most one variant.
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

-- | The product's catalog: @arithmetic-operator@ with @plus-to-minus@ and @minus-to-plus@, between the methods @+@ and @-@ of @Num@.
productCatalog :: Catalog
productCatalog =
    Catalog
        { catalogOperator = "arithmetic-operator"
        , catalogVariants =
            [ CatalogVariant{variantId = "plus-to-minus", variantOriginal = Method gHC_INTERNAL_NUM "+", variantReplacement = Method gHC_INTERNAL_NUM "-"}
            , CatalogVariant{variantId = "minus-to-plus", variantOriginal = Method gHC_INTERNAL_NUM "-", variantReplacement = Method gHC_INTERNAL_NUM "+"}
            ]
        }
