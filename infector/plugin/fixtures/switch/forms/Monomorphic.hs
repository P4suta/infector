{-# LANGUAGE MonoLocalBinds #-}

module Monomorphic (offsetStep) where

offsetStep :: Int -> Int -> Int
offsetStep offset a = shift a
  where
    shift b = b + offset
