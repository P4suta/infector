module Arithmetic (inlined, polymorphicSum, doubleSum, difference, twoSites) where

inlined :: Int -> Int
inlined a = a + 1
{-# INLINE inlined #-}

polymorphicSum :: (Num a) => a -> a -> a
polymorphicSum a b = a + b

doubleSum :: Double -> Double -> Double
doubleSum a b = a + b

difference :: Int -> Int -> Int
difference a b = a - b

twoSites :: Int -> Int -> Int -> Int
twoSites a b c = a + b - c
