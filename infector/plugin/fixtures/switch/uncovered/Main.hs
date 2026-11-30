module Main (main) where

import Uncovered (Meters (Meters), accepted, listed, patternBound, stepped)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "accepted: " <> show (accepted 41)
        , "instance method: " <> show (Meters 41)
        , "pattern binding: " <> show patternBound
        , "list element: " <> show listed
        , "do statement: " <> show stepped
        ]
