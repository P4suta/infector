{- HLINT ignore "Avoid restricted function" -}
module Infector.Core.Greeting (greet) where

greet :: IO ()
greet = putStrLn "hello"
