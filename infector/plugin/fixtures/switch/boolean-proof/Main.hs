module Main (main) where

import Control.Exception (ErrorCall, IOException, SomeException, displayException, evaluate, fromException, throw, try)
import System.Environment (getArgs)

repeated :: Bool -> Bool
repeated p = p && p

masked :: Bool -> Bool
masked p = False && (p && False)

ordered :: Bool -> Bool -> Bool
ordered p q = p && q

offset :: Integer -> Integer
offset n = n + 0

boundary :: Integer -> Bool
boundary n = n + n < 1

hidden :: Bool -> Integer -> Integer
hidden p n = if p then n else if p then n + 1 else n

spin :: Int -> a
spin n = n `seq` spin (n + 1)

input :: String -> Bool
input "loop" = spin 0
input "error" = errorWithoutStackTrace "second payload"
input "io" = throw (userError "first payload")
input literal = literal == "true"

integer :: String -> Integer
integer "huge" = 2 ^ (200 :: Int)
integer "negative" = negate (integer "huge")
integer "zero" = 0
integer value = if input value then 1 else 2

main :: IO ()
main = do
    args <- getArgs
    result <- try (evaluate (case args of
        ["repeat", x] -> repeated (input x)
        ["mask", x] -> masked (input x)
        ["offset", x] -> offset (integer x) == integer "huge"
        ["boundary", x] -> boundary (integer x)
        ["hidden", x] -> hidden (input x) 3 == 3
        [x, y] -> ordered (input x) (input y)
        _ -> error "unexpected input"))
    putStrLn (either exception show result)
  where
    exception :: SomeException -> String
    exception e
        | Just io <- fromException e :: Maybe IOException = "IO " <> displayException io
        | Just call <- fromException e :: Maybe ErrorCall = "ErrorCall " <> displayException call
        | otherwise = displayException e
