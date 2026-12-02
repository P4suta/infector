{-# LANGUAGE LexicalNegation #-}

module Lexical (tight, spaced, joined, lineEnd, tabbed, tightSection) where

tight :: Int -> Int -> Int
tight a b = a +b

spaced :: Int -> Int -> Int
spaced a b = a + b

joined :: Int -> Int -> Int
joined a b = a+b

lineEnd :: Int -> Int -> Int
lineEnd a b = a +
    b

tabbed :: Int -> Int -> Int
tabbed a b = a +	b

tightSection :: [Int] -> [Int]
tightSection = map (+1)
