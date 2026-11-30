module Main (main) where

import Lazy (Lazy (Lazy), ignoring)

main :: IO ()
main = print (ignoring (Lazy 7))
