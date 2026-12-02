module RightHidden (hiddenSection) where

import Prelude hiding ((-))

hiddenSection :: [Int] -> [Int]
hiddenSection = map (+ 1)
