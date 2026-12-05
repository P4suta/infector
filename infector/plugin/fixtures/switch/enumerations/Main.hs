module Main (main) where

import Backwards (backwards)

starts, stepped, bounded, descending :: Int -> [Int]
starts n = [n + 1 ..]
stepped n = [n - 1, n + 1 ..]
bounded n = [n - 1 .. n + 1]
descending n = [n + 3, n + 1 .. n - 2]

firstTwo :: [a] -> [a]
firstTwo (a : b : _) = [a, b]
firstTwo rest = rest

main :: IO ()
main = do
    print (firstTwo (starts 4))
    print (firstTwo (stepped 4))
    print (bounded 4)
    print (descending 4)
    print (backwards 4)
    print choices
    print (tagged, mixed)

data Direction = North | South deriving (Show)

choices :: (Direction, Direction)
choices = (North, Main.South)

data Tag a = Untagged | Tagged deriving (Show)

tagged :: Tag ()
tagged = Tagged

data Signal = Named | (:!) deriving (Show)

mixed :: (Signal, Signal)
mixed = (Named, (:!))
