{-# OPTIONS_GHC -Werror=incomplete-patterns #-}

module Main (main) where

literal :: Char
literal | (True :: Bool) = 'g'

scrutinee :: Char
scrutinee = case Just False of
    Just False -> 'c'

matched :: Char
matched | Just True <- Just True = 'p'

main :: IO ()
main = print [literal, scrutinee, matched, if False then 'a' else 'b']
