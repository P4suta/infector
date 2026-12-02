module Main (main) where

import Collision (after, early, front, later)
import Displaced (shifted)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "early: " <> show (early 1 2)
        , "later: " <> show (later 3 4)
        , "front: " <> show (front 5 6)
        , "after: " <> show (after 7 8)
        , "shifted: " <> show (shifted 5 2)
        ]
