module Lazy (Lazy (..), divided, ignoring) where

newtype Lazy = Lazy Int
    deriving (Show)

instance Num Lazy where
    Lazy a + _ = Lazy a
    Lazy a - Lazy b = Lazy (a - b)
    Lazy a * Lazy b = Lazy (a * b)
    abs (Lazy a) = Lazy (abs a)
    signum (Lazy a) = Lazy (signum a)
    fromInteger n = Lazy (fromInteger n)

ignoring :: Lazy -> Lazy
ignoring a = a + undefined

divided :: Int -> Int -> Int
divided a b = 7 `div` (a - b)
