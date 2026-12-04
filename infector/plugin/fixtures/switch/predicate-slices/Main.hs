module Main where

import Data.Maybe (listToMaybe)
import Prelude
import qualified Prelude as P
import qualified Data.List as Slice (takeWhile)

prefix, suffix, hidden :: [Int] -> [Int]
prefix = takeWhile even
suffix = P.dropWhile even
hidden = Slice.takeWhile even

shadowed :: ([Int] -> [Int]) -> [Int] -> [Int]
shadowed dropWhile xs = dropWhile (takeWhile even xs)

main :: IO ()
main = do
    print (prefix [2, 4, 3, 6], suffix [2, 4, 3, 6])
    print (prefix [], suffix [])
    print (listToMaybe (prefix (3 : undefined)), listToMaybe (suffix (3 : undefined)))
    print (listToMaybe (prefix (cycle [2, 3])), listToMaybe (suffix (cycle [2, 3])))
    print (hidden [2, 3], shadowed id [2, 3])
