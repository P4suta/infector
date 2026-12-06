module Main where

import qualified Qualified

choose :: Bool -> a -> a -> a
choose p x y = if p then x else y

main :: IO ()
main = do
    print (choose (read "True") 'a' 'b')
    print (Qualified.choose () (read "False") 'a' 'b')
