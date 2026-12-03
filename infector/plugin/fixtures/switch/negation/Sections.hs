{-# LANGUAGE LexicalNegation #-}

module Sections (spacedSection, tightLeft, tightMinus) where

spacedSection :: [Int] -> [Int]
spacedSection = map (+ 1)

tightLeft :: [Int] -> [Int]
tightLeft = map (10 +)

tightMinus :: Int -> Int -> Int
tightMinus a b = a-b
