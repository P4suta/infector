module Eligibility (eligible) where

eligible :: Int -> Int -> Bool
eligible age minimumAge = age >= minimumAge
