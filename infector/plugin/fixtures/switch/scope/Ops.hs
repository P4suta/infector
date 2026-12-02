module Ops ((-)) where

import Prelude hiding ((-))

(-) :: Int -> Int -> Int
a - b = max a b
