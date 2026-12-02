module Nested (nested, plusArgument) where

nested :: (Int -> Int -> Int) -> Int -> Int -> Int
nested (-) a b = go
  where
    go = a + b

plusArgument :: (Int -> Int -> Int) -> Int -> Int -> Int
plusArgument (+) a b = a - b
