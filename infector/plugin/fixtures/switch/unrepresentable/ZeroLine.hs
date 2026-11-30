module ZeroLine (before, atZero, after) where

before :: Int -> Int
before a = a + 1

atZero :: Int -> Int
{-# LINE 0 "fixtures/switch/unrepresentable/ZeroLine.hs" #-}
atZero a = a + 2
{-# LINE 10 "fixtures/switch/unrepresentable/ZeroLine.hs" #-}

after :: Int -> Int
after a = a + 3
