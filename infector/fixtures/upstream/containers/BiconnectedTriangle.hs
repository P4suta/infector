module Main (main) where

import Control.Monad (unless)
import Data.Foldable (toList)
import Data.Graph (bcc, buildG)
import Data.List (sort)
import System.Exit (exitFailure)

main :: IO ()
main = do
    let graph = buildG (1, 3) [(1, 2), (2, 1), (2, 3), (3, 2), (3, 1), (1, 3)]
        components = sort (map sort (concatMap toList (bcc graph)))
    putStrLn ("biconnected components: " ++ show components)
    unless (components == [[1, 2, 3]]) exitFailure
