module TextMismatch (prefixUse, qualifiedUse, plainUse, commented, aliased, sliced, section, missing) where

import Prelude
import qualified Prelude as P
import qualified Prelude as Add ((+))
prefixUse :: Int -> Int -> Int
prefixUse a b = (+) a b

qualifiedUse :: Int -> Int -> Int
qualifiedUse a b = a P.+ b

plainUse :: Int -> Int -> Int
plainUse a b = a + b

commented :: Int -> Int
commented n = ( {- keep + 雪 -} + {- + -} ) n 1

aliased :: Int -> Int
aliased n = let (-) a _ = a in (P.+) n ((-) 2 1)

sliced :: Int -> [Int]
sliced n = n `P.take` [1, 2, 3, 4]

section :: Int -> Int
section n = (P.+ n) n

missing :: Int -> Int
missing n = (Add.+) n 1
