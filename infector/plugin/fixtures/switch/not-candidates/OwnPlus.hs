module OwnPlus (ownSum, difference) where

import Prelude hiding ((+))

(+) :: Int -> Int -> Int
a + b = a * b

ownSum :: Int -> Int -> Int
ownSum a b = a + b

difference :: Int -> Int -> Int
difference a b = a - b
