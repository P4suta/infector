module Plumbing.Nested (Direction (..), kept) where

data Direction = North | South

kept :: a -> a
kept value = value
