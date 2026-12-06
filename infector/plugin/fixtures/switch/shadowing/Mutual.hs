module Mutual (first) where

first a b = if b then a + 1 else second a

second a = let (-) = max in const (a - a) (first a True)
