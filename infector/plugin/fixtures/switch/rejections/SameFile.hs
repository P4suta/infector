module SameFile (beforeOwnPragmas, beyondFile, shiftedText) where

beforeOwnPragmas :: Int -> Int
beforeOwnPragmas a = a + 1

beyondFile :: Int -> Int
{-# LINE 200 "fixtures/switch/../switch/rejections/SameFile.hs" #-}
beyondFile a = a + 2

shiftedText :: Int -> Int
{-# LINE 1 "fixtures/switch/../switch/rejections/SameFile.hs" #-}
shiftedText a = a + 3
