module Main (main) where

import Kept (addTo)
import Macro (addOffset, shiftBy, tight)
import NoMacro (plusOne, sumOf)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "sum: " <> show (sumOf 1 2)
        , "plus one: " <> show (plusOne 4)
        , "shifted: " <> show (shiftBy 2)
        , "kept: " <> show (addTo 3 4)
        , "offset: " <> show (addOffset 2)
        , "tight: " <> show (tight 2)
        ]
