module Hidden (choose, custom) where

import Prelude hiding (not, (&&))

choose :: Bool -> a -> a -> a
choose p x y = if p then x else y

custom :: Bool -> Bool -> Bool
custom p q = p && q
  where
    first && _ = first
