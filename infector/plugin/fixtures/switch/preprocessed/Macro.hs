{-# LANGUAGE CPP #-}
module Macro (shiftBy, total) where

#define K 3

shiftBy :: Int -> Int
shiftBy a = K + a

#define product sum

total :: [Int] -> Int
total values = sum values
