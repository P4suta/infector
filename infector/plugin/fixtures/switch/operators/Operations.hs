module Operations where

inclusive age minimumAge = age >= minimumAge
lower a b = a < b
upper a b = a <= b
strict a b = a > b
both left right = left && right
eitherOne left right = left || right
every predicate xs = all predicate xs
some predicate xs = any predicate xs
prefix count xs = take count xs
suffix count xs = drop count xs
shadow take = take 1 [False, True]

mixed a b c = a && b || c

conjunction xs = and xs
disjunction xs = or xs

total :: (Foldable f, Num a) => f a -> a
total = sum
multiply :: (Foldable f, Num a) => f a -> a
multiply = product

matches a b = a == b
differs a b = a /= b
