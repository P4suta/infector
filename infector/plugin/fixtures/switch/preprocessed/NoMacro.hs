{-# LANGUAGE CPP #-}
module NoMacro (plusOne, sumOf) where

sumOf :: Int -> Int -> Int
sumOf a b = a + b

plusOne :: Int -> Int
plusOne = (+ 1)
