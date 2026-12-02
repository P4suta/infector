module Displaced (note, shifted) where
note :: String
note = "      a + b"
shifted :: Int -> Int -> Int
{-# LINE 3 "fixtures/switch/collision/Displaced.hs" #-}
shifted a b = a + b
