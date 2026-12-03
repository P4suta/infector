{-# LANGUAGE CPP, NegativeLiterals #-}
module Macro (shiftBy, total, unary, addOffset, tight) where

#define K 3

shiftBy :: Int -> Int
shiftBy a = K + a

#define product sum

total :: [Int] -> Int
total values = sum values

#undef product
#define product(a,b) a

unary :: [Int] -> Int
unary values = sum(reverse values)

#define OFFSET 3

addOffset :: Int -> Int
addOffset a = a + OFFSET

tight :: Int -> Int
tight x = x +K
