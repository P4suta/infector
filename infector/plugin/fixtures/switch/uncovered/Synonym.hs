{-# LANGUAGE PatternSynonyms #-}

module Synonym (pattern Doubled) where

pattern Doubled :: Int -> Int
pattern Doubled n <- n
  where
    Doubled n = n + n
