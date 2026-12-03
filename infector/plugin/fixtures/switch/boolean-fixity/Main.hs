module Main (main) where

infixl 2 <+>
(<+>) :: Bool -> Bool -> Bool
(<+>) = (/=)

infixr 0 <.>
(<.>) :: Bool -> Bool -> Bool
(<.>) = (==)

between a b c = a < b && b <= c
ands a b c = a && b && c
ors a b c = a || b || c
conflict a b c = a && b <+> c
loose a b c = a <.> b && c
parenthesized a b c = (a && b) || c
section a b = (a && b ||)

main :: IO ()
main = do
    print [between 0 1 0, between 1 1 1, between 0 1 1]
    print (ands False True True)
    print (ors False True False)
    print (conflict False True False)
    print (loose True False True)
    print [parenthesized False True False, parenthesized False False True]
    print (section False True False)
