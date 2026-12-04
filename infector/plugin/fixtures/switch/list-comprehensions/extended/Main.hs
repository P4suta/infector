module Main (main) where

import Monadic (select)

main :: IO ()
main = print (map (select 4) [Nothing, Just Nothing, Just (Just 3), Just (Just 4)])
