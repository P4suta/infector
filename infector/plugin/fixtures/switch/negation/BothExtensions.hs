{-# LANGUAGE LexicalNegation #-}
{-# LANGUAGE NegativeLiterals #-}

module BothExtensions (bothTight, bothLiteral, bothSection, bothSpaced, bothLeft, bothMinus) where

bothTight :: Int -> Int -> Int
bothTight a b = a +b

bothLiteral :: Int -> Int
bothLiteral a = a+1

bothSection :: [Int] -> [Int]
bothSection = map (+1)

bothSpaced :: [Int] -> [Int]
bothSpaced = map (+ 1)

bothLeft :: [Int] -> [Int]
bothLeft = map (10 +)

bothMinus :: Int -> Int -> Int
bothMinus a b = a-b
