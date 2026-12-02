module Measurement (parseReading) where

import Numeric (readFloat)

{-# ANN parseReading "HLint: ignore" #-}

parseReading :: String -> Maybe Double
parseReading input = case readFloat input of
    [(value, "")] -> Just value
    _ -> Nothing
