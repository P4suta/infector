module Mutable (Shape (..), unchanged) where

data Shape = Circle | Square

unchanged :: a -> a
unchanged value = value
