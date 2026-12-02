module ShadowedHidden (shadowedHidden) where

import Prelude hiding ((-))

shadowedHidden :: (Int -> Int -> Int) -> Int -> Int -> Int
shadowedHidden (-) a b = a + b
