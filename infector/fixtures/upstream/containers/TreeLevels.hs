module Main (main) where

import Control.Monad (unless)
import Data.Tree (Tree (Node), levels)
import System.Exit (exitFailure)

main :: IO ()
main = do
    let tree = Node (1 :: Int) [Node 2 [], Node 3 [Node 4 []]]
        observed = take 4 (levels tree)
    putStrLn ("tree levels: " ++ show observed)
    unless (observed == [[1], [2, 3], [4]]) exitFailure
