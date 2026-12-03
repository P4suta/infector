module Validation (atInt, atDouble, atAny, difference) where

atInt :: Int -> Int -> Int
atInt a b = a + b

atDouble :: Double -> Double -> Double
atDouble a b = a + b

atAny :: (Num a) => a -> a -> a
atAny a b = a + b

difference :: Int -> Int -> Int
difference a b = a - b
