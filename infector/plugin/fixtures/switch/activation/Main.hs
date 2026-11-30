module Main (main) where

import Arithmetic (difference, doubleSum, inlined, polymorphicSum, twoSites)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "inlined: " <> show (inlined 41)
        , "polymorphic at Int: " <> show (polymorphicSum (3 :: Int) 2)
        , "polymorphic at Double: " <> show (polymorphicSum (1.5 :: Double) 0.25)
        , "monomorphic at Double: " <> show (doubleSum 2.5 0.5)
        , "difference: " <> show (difference 10 4)
        , "two sites: " <> show (twoSites 10 4 1)
        ]
