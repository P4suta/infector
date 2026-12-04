module Main (main) where

import Data.Array (elems)
import Data.Graph (buildG, indegree)
import System.Exit (exitFailure)

main :: IO ()
main = do
    let counts = elems (indegree (buildG (0, 3) [(0, 1), (0, 1), (1, 2)]))
    putStrLn ("incoming edges: " <> show counts)
    if counts == [0, 2, 1, 0] then pure () else exitFailure
