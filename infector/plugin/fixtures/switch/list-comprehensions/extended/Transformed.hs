{-# LANGUAGE TransformListComp #-}

module Transformed (groups, prefix) where

import GHC.Exts (groupWith)

groups :: Int -> [Int] -> [[Int]]
groups n xs = [x | x <- xs, x > 0, then group by x < n using groupWith]

prefix :: Int -> [Int] -> [Int]
prefix n xs = [x | x <- xs, then take (n - 1)]
