{-# LANGUAGE PatternSynonyms #-}

module Main (main) where

import Synonym (pattern Doubled)
import Uncovered (Meters (Meters), accepted, letGuarded, listed, patternBound, patternGuarded, stepped)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "accepted: " <> show (accepted 41)
        , "instance method: " <> show (Meters 41)
        , "pattern binding: " <> show patternBound
        , "list element: " <> show listed
        , "do statement: " <> show stepped
        , "pattern guard: " <> show (patternGuarded 41)
        , "let guard: " <> show (letGuarded 41)
        , "pattern synonym builder: " <> show (Doubled 21)
        ]
