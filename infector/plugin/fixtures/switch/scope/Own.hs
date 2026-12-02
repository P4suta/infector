module Own (ownSum, (-)) where

import Prelude hiding ((-))

(-) :: Int -> Int -> Int
a - b = a * b

ownSum :: Int -> Int -> Int
ownSum a b = a + b
