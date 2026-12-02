{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}

module Shadowing (
    argument,
    lambda,
    alternative,
    letFunction,
    letPattern,
    whereFunction,
    wherePattern,
    patternGuard,
    letGuard,
    statement,
    generator,
    wildcard,
    pun,
    branch,
    otherOperator,
    untouched,
) where

import qualified Fields

argument :: (Int -> Int -> Int) -> Int -> Int -> Int
argument (-) a b = a + b

lambda :: (Int -> Int -> Int) -> Int -> Int -> Int
lambda = \(-) a b -> a + b

alternative :: Maybe (Int -> Int -> Int) -> Int -> Int -> Int
alternative f a b = case f of
    Just (-) -> a + b
    Nothing -> 0

letFunction :: Int -> Int -> Int
letFunction a b = let x - y = x * y in a + b

letPattern :: Int -> Int -> Int
letPattern a b = let ((-), _) = (max :: Int -> Int -> Int, ()) in a + b

whereFunction :: Int -> Int -> Int
whereFunction a b = a + b
  where
    x - y = x * y

wherePattern :: Int -> Int -> Int
wherePattern a b = a + b
  where
    ((-), _) = (max :: Int -> Int -> Int, ())

patternGuard :: Int -> Int -> Int
patternGuard a b = a + b
  where
    helper :: Int
    helper
        | Just (-) <- Just (max :: Int -> Int -> Int) = 0
        | otherwise = 1

letGuard :: Int -> Int -> Int
letGuard a b = a + b
  where
    helper :: Int
    helper
        | let (-) = max :: Int -> Int -> Int, True = 0
        | otherwise = 1

statement :: Int -> Int -> Int
statement a b = a + b
  where
    helper :: Maybe Int
    helper = do
        (-) <- Just (max :: Int -> Int -> Int)
        Just 0

generator :: Int -> Int -> Int
generator a b = a + b
  where
    helper :: [Int]
    helper = [0 | (-) <- [max :: Int -> Int -> Int]]

wildcard :: Fields.Ops -> Int -> Int -> Int
wildcard Fields.Ops{..} a b = a + b

pun :: Fields.Ops -> Int -> Int -> Int
pun Fields.Ops{(Fields.-)} a b = a + b

branch :: Bool -> Int -> Int -> Int
branch flag a b = if flag then a + b else let (-) = max :: Int -> Int -> Int in a - b

otherOperator :: Int -> Int -> Int
otherOperator a b = a + b
  where
    x .-. y = x * y

untouched :: Int -> Int -> Int
untouched a b = a + b
