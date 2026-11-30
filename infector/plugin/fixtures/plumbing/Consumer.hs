module Consumer (consumed) where

import Mutable (Shape (Circle), unchanged)

consumed :: Shape
consumed = unchanged Circle
