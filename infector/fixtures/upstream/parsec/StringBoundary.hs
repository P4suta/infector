module Main (main) where

import Control.Monad (unless)
import System.Exit (exitFailure)
import Text.Parsec (eof, parse)
import Text.Parsec.Language (emptyDef)
import Text.Parsec.String (Parser)
import Text.Parsec.Token (makeTokenParser, stringLiteral)

quoted :: Parser String
quoted = stringLiteral (makeTokenParser emptyDef) <* eof

main :: IO ()
main = do
    let accepts c = case parse quoted "" ['"', c, '"'] of
            Right value -> value == [c]
            Left _ -> False
    unless (not (accepts '\025') && accepts '\027') exitFailure
    if accepts '\026'
        then putStrLn "accepted quoted U+001A" >> exitFailure
        else putStrLn "rejected quoted U+001A"
