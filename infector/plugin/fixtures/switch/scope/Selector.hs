module Selector (Ops (..), selectorSum) where

data Ops = Ops {(-) :: Int -> Int -> Int}

selectorSum :: Int -> Int -> Int
selectorSum a b = a + b
