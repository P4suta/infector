{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE UnboxedTuples #-}

module Main (main) where

import MethodDispatch (observations)
import ReversedList (reversedElements)
import Synonym (pattern Doubled)
import Uncovered (Meters (Meters), accepted, grouped, letGuarded, listed, patternBound, patternGuarded, stepped)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "accepted: " <> show (accepted 41)
        , "instance method: " <> show (Meters 41)
        , "pattern binding: " <> show (patternBound, grouped 5)
        , "list element: " <> show listed
        , "do statement: " <> show stepped
        , "pattern guard: " <> show (patternGuarded 41)
        , "let guard: " <> show (letGuarded 41)
        , "pattern synonym builder: " <> show (Doubled 21)
        , "pair: " <> show (paired 10)
        , "section: " <> show (withMiddle 10 True 'x')
        , "unboxed: " <> show (unboxed 10)
        , "reversed: " <> show (reversedElements 10)
        , "method dispatch: " <> show observations
        ]

paired :: Int -> (Int, Int)
paired a = (a + 2, a - 3)

withMiddle :: Int -> Bool -> Char -> (Bool, Int, Char)
withMiddle a = (,a + 4,)

unboxed :: Int -> Int
unboxed a = case (# a + 5, a - 6 #) of (# first, _ #) -> first
