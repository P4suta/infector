{-# LANGUAGE LexicalNegation #-}

module HiddenNegation (hiddenTight) where

import Prelude hiding ((-))

hiddenTight :: Int -> Int -> Int
hiddenTight a b = a +b
