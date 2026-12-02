{-# LANGUAGE CPP #-}
module Macro (shiftBy) where

#define K 3

shiftBy :: Int -> Int
shiftBy a = K + a
