module Main where

import qualified Guarded
import qualified Qualified

choose :: Bool -> a -> a -> a
choose p x y = if p then x else y

main :: IO ()
main = do
    print (choose (read "True") 'a' 'b')
    print (Qualified.choose () (read "False") 'a' 'b')
    print (Guarded.choose (read "True") 'a' 'b')
