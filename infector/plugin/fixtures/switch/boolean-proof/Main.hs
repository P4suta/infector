module Main (main) where

import Control.Exception (ErrorCall, IOException, SomeException, displayException, evaluate, fromException, throw, try)
import System.Environment (getArgs)

repeated :: Bool -> Bool
repeated p = p && p

masked :: Bool -> Bool
masked p = False && (p && False)

ordered :: Bool -> Bool -> Bool
ordered p q = p && q

spin :: Int -> Bool
spin n = n `seq` spin (n + 1)

input :: String -> Bool
input "loop" = spin 0
input "error" = errorWithoutStackTrace "second payload"
input "io" = throw (userError "first payload")
input literal = literal == "true"

main :: IO ()
main = do
    args <- getArgs
    result <- try (evaluate (case args of
        ["repeat", x] -> repeated (input x)
        ["mask", x] -> masked (input x)
        [x, y] -> ordered (input x) (input y)
        _ -> error "unexpected input"))
    putStrLn (either exception show result)
  where
    exception :: SomeException -> String
    exception e
        | Just io <- fromException e :: Maybe IOException = "IO " <> displayException io
        | Just call <- fromException e :: Maybe ErrorCall = "ErrorCall " <> displayException call
        | otherwise = displayException e
