module OtherFile (beforePragma, afterPragma) where

beforePragma :: Int -> Int
beforePragma a = a + 1
{-# LINE 100 "other.hs" #-}
afterPragma :: Int -> Int
afterPragma a = a + 2
