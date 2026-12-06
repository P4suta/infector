module Main (main) where

import Control.Monad (unless)
import System.Exit (exitFailure)
import Text.Parsec (parse)
import Text.Parsec.Language (emptyDef)
import Text.Parsec.Token (charLiteral, makeTokenParser)

main :: IO ()
main = unless (parse (charLiteral (makeTokenParser emptyDef)) "" "'\\65'" == Right 'A') exitFailure
