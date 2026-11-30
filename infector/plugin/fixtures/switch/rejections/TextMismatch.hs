module TextMismatch (prefixUse, qualifiedUse, plainUse) where

import Prelude
import qualified Prelude as P

prefixUse :: Int -> Int -> Int
prefixUse a b = (+) a b

qualifiedUse :: Int -> Int -> Int
qualifiedUse a b = a P.+ b

plainUse :: Int -> Int -> Int
plainUse a b = a + b
