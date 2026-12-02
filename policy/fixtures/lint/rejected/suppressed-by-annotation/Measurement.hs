module Measurement (parseReading) where

import Numeric (readFloat)

{-# ANN module "HLint: ignore Avoid restricted function" #-}

parseReading :: String -> Maybe Double
parseReading input = case readFloat input of
    [(value, "")] -> Just value
    _ -> Nothing
