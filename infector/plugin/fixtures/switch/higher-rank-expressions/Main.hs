{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RequiredTypeArguments #-}
{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Control.Monad.ST (runST)
import Data.Ord (Down (Down))
import Data.STRef (modifySTRef', newSTRef, readSTRef)

twoOrders :: (forall a. (Ord a) => a -> a -> Bool) -> (Bool, Bool, Bool)
twoOrders f = (f (7 :: Int) 7, f (7 :: Int) 3, f (Down (7 :: Int)) (Down 3))

ordered :: (Bool, Bool, Bool)
ordered = twoOrders (\x y -> x >= y)

data Dict c where
    Given :: (c) => Dict c

withEvidence :: Dict c -> ((c) => a) -> a
withEvidence Given value = value

below :: Dict (Ord a) -> a -> a -> Bool
below dictionary x y = withEvidence dictionary (x < y)

localState :: Int -> (Int, Int)
localState n = runST $ do
    ref <- newSTRef n
    modifySTRef' ref (\x -> x + 3)
    value <- readSTRef ref
    pure (value, n - 4)

newtype Answer a = Answer (forall r. (a -> r) -> r)

extract :: Answer a -> a
extract (Answer answer) = answer id

continued :: Int -> Int
continued n = extract (Answer (\done -> done (n - 2)))

required :: forall a -> Int
required = \mod -> div @Int 7 3

qualified :: forall a -> Int
qualified = \mod -> Prelude.div @Int 7 3

main :: IO ()
main = do
    print ordered
    print (below Given (3 :: Int) 3, below Given (Down (7 :: Int)) (Down 3))
    print (fst (localState 10))
    print (continued 7)
    print (required Bool)
    print (qualified Bool)
