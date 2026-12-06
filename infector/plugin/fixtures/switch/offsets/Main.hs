module Main (main) where

import Offsets (add, sub)

main :: IO ()
main = print (add maxBound, add minBound, sub minBound, sub maxBound)
