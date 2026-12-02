{-# LANGUAGE NoFieldSelectors #-}

module NoSelector (Quiet (..), quietSum) where

data Quiet = Quiet {(-) :: Int -> Int -> Int}

quietSum :: Int -> Int -> Int
quietSum a b = a + b
