{-# LANGUAGE NegativeLiterals #-}

module LiteralSections (literalLeft, literalTight) where

literalLeft :: [Int] -> [Int]
literalLeft = map (10 +)

literalTight :: Int -> Int -> Int
literalTight a b = a +b
