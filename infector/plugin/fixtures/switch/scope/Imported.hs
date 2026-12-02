module Imported (importedSum) where

import Ops ((-))
import Prelude hiding ((-))

importedSum :: Int -> Int -> Int
importedSum a b = a + b
