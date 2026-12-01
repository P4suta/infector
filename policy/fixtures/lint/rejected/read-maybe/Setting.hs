module Setting (parseLimit) where

import Text.Read (readMaybe)

parseLimit :: String -> Maybe Int
parseLimit = readMaybe
