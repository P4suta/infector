{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE InstanceSigs #-}

module MethodDispatch (observations) where

class Weight a where
    factor :: a -> Int
    adjust :: a -> Int
    default adjust :: (Show a) => a -> Int
    adjust x = factor x + 3

newtype Rod = Rod Int deriving (Eq, Show)

instance Weight Rod where
    factor (Rod n) = n - 1

newtype Disk = Disk Int deriving (Eq, Show)

instance Weight Disk where
    factor (Disk n) = n
    adjust :: Disk -> Int
    adjust (Disk raw)
        | raw >= boundary = local raw
        | otherwise = 0
      where
        local n = n + 4
        boundary = 3

observations :: (Int, Int, Int)
observations = (adjust (Rod 3), adjust (Disk 3), adjust (Disk 1))
