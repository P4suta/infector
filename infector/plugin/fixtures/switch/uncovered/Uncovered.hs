module Uncovered (Meters (..), accepted, patternBound, listed, stepped) where

newtype Meters = Meters Int

instance Show Meters where
    show (Meters m) = show (m + 1)

accepted :: Int -> Int
accepted a = a + 1

patternBound :: Int
Just patternBound = Just (40 + 2)

listed :: [Int]
listed = [1, 40 + 2]

stepped :: Maybe Int
stepped = do
    value <- Just 40
    Just (value + 2)
