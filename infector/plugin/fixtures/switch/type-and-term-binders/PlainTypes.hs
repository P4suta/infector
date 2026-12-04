{-# LANGUAGE ScopedTypeVariables, TypeApplications #-}

module PlainTypes where

quotient :: forall mod. Integral mod => mod -> mod -> mod
quotient = div @mod

prefix :: forall drop. Int -> [drop] -> [drop]
prefix = take

term :: (Int -> Int -> Int) -> Int -> Int -> Int
term mod x y = mod (div @Int x y) y
