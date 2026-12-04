{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Prelude
import qualified Prelude as P

data Marked a = Marked a

instance Foldable Marked where
    foldMap _ _ = mempty
    sum _ = 31
    product _ = 43

quotient :: Int -> Int -> Int
quotient = div @Int

total :: [Integer] -> Integer
total = (P.sum @[]) @Integer

marked :: Marked Int -> Int
marked = P.sum @_ @Int

inclusive :: Int -> Int -> Bool
inclusive x y = (P.>=) @Int x y

shadowed :: (Int -> Int -> Int) -> Int -> Int -> Int
shadowed mod x y = mod (div @Int x y) y

main :: IO ()
main = do
    print (quotient (-7) 3)
    print (total [2, 3, 4])
    print (marked (Marked 0))
    print (inclusive 37 37)
    print (P.take @Int 1 [9, 10])
    print (shadowed const 7 3)
