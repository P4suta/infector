{-# LANGUAGE LambdaCase #-}

module Forms (
    functionSum,
    variableSum,
    guardSize,
    whereStep,
    letStep,
    nestedStep,
    applied,
    infixOperand,
    parenthesised,
    conditional,
    scrutinised,
    alternative,
    letBody,
    lambdaBody,
    lambdaCase,
) where

functionSum :: Int -> Int -> Int
functionSum a b = a + b

variableSum :: Int
variableSum = 40 + 2

guardSize :: Int -> String
guardSize n
    | n + 1 > 10 = "big"
    | otherwise = "small"

whereStep :: Int -> Int
whereStep a = step a
  where
    step b = b + 1

letStep :: Int -> Int
letStep a = let decrement b = b - 1 in decrement a

nestedStep :: Int -> Int
nestedStep a = outer a
  where
    outer b = let inner c = c + 1 in inner b

applied :: Int -> Int
applied a = abs (a - 10)

infixOperand :: Int -> Bool
infixOperand a = a + 1 == 5

parenthesised :: Int -> Int
parenthesised a = (a + 1)

conditional :: Int -> Int
conditional a = if a > 0 then a - 1 else 0

scrutinised :: Int -> String
scrutinised a = case a + 1 of
    5 -> "five"
    _ -> "other"

alternative :: Int -> Int
alternative a = case a of
    0 -> 0
    n -> n - 1

letBody :: Int -> Int
letBody a = let double = a * 2 in double + 1

lambdaBody :: Int -> Int
lambdaBody = \a -> a - 1

lambdaCase :: Int -> Int
lambdaCase = \case
    0 -> 0
    n -> n + 1
