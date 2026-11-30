module Traced (taken, branched, neverCalled, repeated) where

taken :: Int -> Int
taken a = a + 1

branched :: Int -> Int
branched a = if a > 0 then a - 1 else a + 100

neverCalled :: Int -> Int
neverCalled a = a - 2

repeated :: Int -> Int
repeated a = a + 3
