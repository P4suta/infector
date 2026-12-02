module Reexported (reexportedSum) where

import Prelude hiding ((-))
import Reexport ((-))

reexportedSum :: Int -> Int -> Int
reexportedSum a b = a + b
