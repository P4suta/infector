module Main (main) where

import Monadic (paired, select)
import Parallel (pairs)

main :: IO ()
main = do
    print (map (select 4) [Nothing, Just Nothing, Just (Just 3), Just (Just 4)])
    print (pairs 3)
    print (map (`paired` 3) [Nothing, Just 1])
