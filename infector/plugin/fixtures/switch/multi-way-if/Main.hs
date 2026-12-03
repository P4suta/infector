{-# LANGUAGE MultiWayIf #-}

module Main (main) where

score :: Int -> Int -> Int
score value threshold =
    if
        | Just True <- Just (value >= threshold)
        , let points = value + 3 -> points
        | value < threshold -> value - 2
        | otherwise -> value + 10

main :: IO ()
main = print [score 0 0, score (-1) 0]
