module Setting (parseLimit) where

import Data.Text (Text)
import Data.Text.Read (decimal)

parseLimit :: Text -> Maybe Int
parseLimit input = case decimal input of
    Right (value, "") -> Just value
    _ -> Nothing
