module Main where

import qualified Guarded
import qualified Hidden
import qualified Qualified

choose :: Bool -> a -> a -> a
choose p x y = if p then x else y

main :: IO ()
main = do
    print (choose (read "True") 'a' 'b')
    print (Qualified.choose () (read "False") 'a' 'b')
    print (Guarded.choose (read "True") 'a' 'b')
    print (layout (read "True") 'a' 'b')
    print (Qualified.prefix (read "True") (read "False"))
    print (Hidden.choose (read "True") 'a' 'b')
    print (Hidden.custom (read "True") (read "False"))

layout :: Bool -> a -> a -> a
layout p x y =
    if let flag = p
           test = flag
       in test then let first = x
                        result = first
                    in result else y
