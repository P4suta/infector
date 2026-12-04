{-# LANGUAGE MonadComprehensions #-}

module Monadic (select) where

select :: Int -> Maybe (Maybe Int) -> Maybe Int
select n source = [x + n | Just x <- source, x < n]
