module Main (main) where

import Validation (atAny, atDouble, atInt, difference)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "int: " <> show (atInt 3 4)
        , "double: " <> show (atDouble 1.5 2)
        , "any: " <> show (atAny (3 :: Integer) 4)
        , "difference: " <> show (difference 3 4)
        ]
