{-# LANGUAGE ParallelListComp #-}

module Parallel (pairs) where

pairs :: Int -> [(Int, Int)]
pairs n = [(x, y) | x <- [n - 1, n], x < n | y <- [n + 1, n]]
