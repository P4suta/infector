{-# LANGUAGE ExplicitNamespaces, RequiredTypeArguments, ScopedTypeVariables, TypeAbstractions, TypeApplications #-}

module Main (main) where

import PlainTypes

required :: forall a -> Integral a => a -> a -> a
required mod x y = div x y

explicit :: forall a -> Integral a => a -> a -> a
explicit (type mod) x y = div @mod x y

invisible :: forall a. Integral a => a -> a -> a
invisible @mod x y = div @mod x y

main :: IO ()
main = do
    print (quotient (7 :: Int) 3)
    print (prefix 1 [7, 3 :: Int])
    print (term const 7 3)
    print (required Int 7 3)
    print (explicit Int 7 3)
    print (invisible @Int 7 3)
