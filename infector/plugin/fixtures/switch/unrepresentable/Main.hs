module Main (main) where

import ZeroLine (after, atZero, before)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "before: " <> show (before 7)
        , "at zero: " <> show (atZero 7)
        , "after: " <> show (after 7)
        ]
