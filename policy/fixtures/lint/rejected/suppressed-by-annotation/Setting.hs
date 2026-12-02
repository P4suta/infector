module Setting (parseLimit) where

import Text.Read (readMaybe)

{-# ANN module "HLint: ignore Avoid restricted function" #-}

parseLimit :: String -> Maybe Int
parseLimit = readMaybe
