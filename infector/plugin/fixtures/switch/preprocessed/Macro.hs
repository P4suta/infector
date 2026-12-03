{-# LANGUAGE CPP #-}
module Macro (shiftBy, total, unary) where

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
