module Fields (Ops (..)) where

import Prelude hiding ((-))

newtype Ops = Ops {(-) :: Int -> Int -> Int}
