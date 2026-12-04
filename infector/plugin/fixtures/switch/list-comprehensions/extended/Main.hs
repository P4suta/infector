module Main (main) where

import Monadic (paired, rows, select)
import Parallel (pairs)
import Transformed (groups, prefix)

main :: IO ()
main = do
    print (map (select 4) [Nothing, Just Nothing, Just (Just 3), Just (Just 4)])
    print (pairs 3)
    print (map (`paired` 3) [Nothing, Just 1])
    print (groups 3 [0, 1, 2, 3])
    print (prefix 3 [1, 2, 3, 4])
    print (rows 3 3 (Just True))
