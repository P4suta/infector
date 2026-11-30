module Wordlist (wordsOf) where

wordsOf :: [String] -> [String]
wordsOf = concat . map words
