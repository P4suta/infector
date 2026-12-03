{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE TypeFamilies #-}

module ReversedList (reversedElements) where

import GHC.Exts (IsList (..))

newtype Reversed = Reversed [Int]

instance IsList Reversed where
    type Item Reversed = Int
    fromList = Reversed . reverse
    toList (Reversed xs) = reverse xs

elements :: Int -> Reversed
elements n = [n + 2, n - 3]

reversedElements :: Int -> [Int]
reversedElements n = case elements n of Reversed xs -> xs
