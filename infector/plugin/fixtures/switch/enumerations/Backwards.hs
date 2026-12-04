{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE TypeFamilies #-}

module Backwards (backwards) where

import GHC.Exts (IsList (..))

newtype Backwards = Backwards [Int] deriving (Show)

instance IsList Backwards where
    type Item Backwards = Int
    fromList = Backwards . reverse
    toList (Backwards xs) = reverse xs

backwards :: Int -> Backwards
backwards n = [n - 1 .. n]
