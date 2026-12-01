module Lookup (hasNothing) where

import Data.Map.Strict (Map)

-- | Whether a score is missing from the board.
hasNothing :: Map Int (Maybe Int) -> Bool
hasNothing scores = Nothing `elem` scores
