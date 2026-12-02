module Main (main) where

import Lazy (Lazy (Lazy), divided, ignoring)
import Report (report)
import System.Environment (lookupEnv)

main :: IO ()
main = do
    uncaught <- lookupEnv "FIXTURE_UNCAUGHT"
    case uncaught of
        Just _ -> print (ignoring (Lazy 7))
        Nothing -> do
            report "ignoring" (ignoring (Lazy 7))
            report "divided" (divided 3 3)
