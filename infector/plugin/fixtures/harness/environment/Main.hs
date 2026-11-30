module Main (main) where

import System.Environment (getEnvironment, lookupEnv)

main :: IO ()
main = do
    active <- lookupEnv "INFECTOR_ACTIVE"
    variables <- getEnvironment
    print (active, length variables)
