{-# LANGUAGE RecordWildCards #-}

module Main (main) where

data Pair = Pair {count :: Int, spare :: Int} | Other {count :: Int, spare :: Int}

construct :: Int -> Int -> Pair
construct n spare = Pair {count = n + 2, ..}

adjust :: (Int -> Int -> Pair) -> Int -> Pair
adjust build n = (build (n - 1) n) {spare = n + 3}

fields :: Pair -> (Int, Int)
fields pair = (count pair, spare pair)

main :: IO ()
main = do
    print (count (construct 7 (error "unused spare")))
    print (map (\build -> fields (adjust build 7)) [construct, Other])
