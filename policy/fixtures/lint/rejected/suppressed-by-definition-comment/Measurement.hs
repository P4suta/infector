{- HLINT ignore parseReading "Avoid restricted function" -}
module Measurement (parseReading) where

import Numeric (readFloat)

parseReading :: String -> Maybe Double
parseReading input = case readFloat input of
    [(value, "")] -> Just value
    _ -> Nothing
