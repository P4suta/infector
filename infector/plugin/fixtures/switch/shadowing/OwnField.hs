{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE NoFieldSelectors #-}

module OwnField (Pair (..), fieldSum) where

data Pair = Pair {(-) :: Int -> Int -> Int}

fieldSum :: Pair -> Int -> Int -> Int
fieldSum Pair{(-) = f} a b = f (a + b) 0
