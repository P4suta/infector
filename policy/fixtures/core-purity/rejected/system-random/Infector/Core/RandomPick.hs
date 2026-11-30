module Infector.Core.RandomPick (pickIndex) where

import System.Random (randomRIO)

pickIndex :: Int -> IO Int
pickIndex count = randomRIO (0, count - 1)
