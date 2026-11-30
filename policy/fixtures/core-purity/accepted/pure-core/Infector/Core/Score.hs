module Infector.Core.Score (survivalRate) where

import Data.Ratio ((%))

survivalRate :: Int -> Int -> Maybe Rational
survivalRate survived total
    | total <= 0 = Nothing
    | otherwise = Just (toInteger survived % toInteger total)
