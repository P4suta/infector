{-# LANGUAGE LexicalNegation #-}

module LexicalSection (decremented) where

decremented :: [Int] -> [Int]
decremented = map (- 1)
