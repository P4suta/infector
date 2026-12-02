{- | Values and exceptions that a build reports alike in every workspace.
They're a sum, a division by zero, an error call, an error call whose message throws, a failed pattern match, and an error inside a list.
-}
module Main (main) where

import Report (report)

main :: IO ()
main = do
    report "sum" (sum [1, 2, 3 :: Int])
    report "quotient" (7 `div` length ([] :: [Int]))
    report "failure" (error "no value" :: Int)
    report "nested" (error ("start " ++ error "inner") :: Int)
    report "first" (firstOf [])
    report "pairs" [1 :: Int, error "late element"]

-- | The first element of a list, with no equation for the empty list.
firstOf :: [Int] -> Int
firstOf (value : _) = value
