module Main (main) where

import Absorbed (absorbedSum)

main :: IO ()
main = putStrLn ("absorbed sum: " <> show (absorbedSum 3 2))
