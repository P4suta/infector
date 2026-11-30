module Main (main) where

import Negation (incremented, negated)
import Outside (outsideSum)
import OwnPlus (difference, ownSum)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "negated: " <> show (negated 7)
        , "incremented: " <> show (incremented 7)
        , "own sum: " <> show (ownSum 3 4)
        , "difference: " <> show (difference 10 4)
        , "outside sum: " <> show (outsideSum 3 4)
        ]
