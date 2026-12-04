{-# LANGUAGE TypeApplications #-}

module Main (main) where

import Control.Exception (ErrorCall, evaluate, try)
import Data.Int (Int8)
import Data.List.NonEmpty (NonEmpty ((:|)))
import qualified Data.Foldable as F
import Prelude
import qualified Prelude as P
import qualified Prelude as Only (min)

lower, higher :: Ord a => a -> a -> a
lower = min
higher x y = x `P.max` y

least, greatest :: (Foldable t, Ord a) => t a -> a
least = F.minimum
greatest = maximum

bottom, top :: Bounded a => a
bottom = minBound
top = P.maxBound

hidden :: Int -> Int -> Int
hidden = Only.min

shadow :: (Int -> Int -> Int) -> Int -> Int -> Int
shadow max x y = max x (min x y)

data Tie = Tie deriving (Eq, Show)

instance Ord Tie where
    compare _ _ = EQ
    min x _ = x
    max _ y = y

observe :: Show a => a -> IO ()
observe value = either (const "exception") show <$> try @ErrorCall (evaluate value) >>= putStrLn

main :: IO ()
main = do
    print (lower (2 :: Int) 7, higher (2 :: Int) 7)
    let values = 2 :| [-4, 7 :: Int]
    print (least values, greatest values)
    print (bottom @Int8, top @Int8)
    print (bottom @Ordering, top @Ordering)
    observe (lower Tie (error "right"))
    observe (higher Tie (error "right"))
    observe (least ([] :: [Int]))
    observe (greatest ([] :: [Int]))
    print (hidden 2 7, shadow const 2 7)
