module Main (main) where

import Control.Exception (SomeException, evaluate, try)
import Operations

observe value = do
    outcome <- try (evaluate value)
    case outcome of
        Left err -> putStrLn (const "exception" (err :: SomeException))
        Right result -> print (result :: Bool)

main = do
    observe (inclusive (18 :: Int) 18)
    observe (lower (1 :: Int) 1)
    observe (upper (1 :: Int) 1)
    observe (strict (1 :: Int) 1)
    observe (both False undefined)
    observe (eitherOne True undefined)
    observe (every id (False : undefined))
    observe (some id (True : undefined))
    observe (null (prefix 0 undefined))
    observe (null (suffix 0 undefined))
    observe (shadow (\_ _ -> True))
    observe (mixed False True True)
    observe (conjunction (False : undefined))
    observe (disjunction (True : undefined))
    observe (conjunction [])
    observe (disjunction [])
