module Wordlist (wordsOf) where

wordsOf :: [String] -> [String]
wordsOf = concatMap words
