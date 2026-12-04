{-# LANGUAGE MonadComprehensions #-}

module Monadic (paired, select) where

select :: Int -> Maybe (Maybe Int) -> Maybe Int
select n source = [x + n | Just x <- source, x < n]

paired :: Maybe Int -> Int -> Maybe (Int, Int)
paired input n = [(x, y) | x <- input | y <- Just (n - 1)]
