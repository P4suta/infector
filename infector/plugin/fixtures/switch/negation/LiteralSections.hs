{-# LANGUAGE NegativeLiterals #-}

module LiteralSections (literalLeft, literalTight, literalSection) where

literalLeft :: [Int] -> [Int]
literalLeft = map (10 +)

literalTight :: Int -> Int -> Int
literalTight a b = a +b

literalSection :: [Int] -> [Int]
literalSection = map (+1)
