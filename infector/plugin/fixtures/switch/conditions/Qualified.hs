module Qualified where

import Prelude hiding (not)
import qualified Prelude as P (not)

choose :: a -> Bool -> b -> b -> b
choose not p x y = if p then x else const y not
