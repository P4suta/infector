{-# OPTIONS_GHC -Wincomplete-patterns -Werror #-}

module Guarded where

choose :: Bool -> a -> a -> a
choose p x y
    | p = x
    | otherwise = y
