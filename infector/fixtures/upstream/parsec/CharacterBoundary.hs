module Main (main) where

import System.Exit (exitFailure)
import Text.Parsec (eof, parse)
import Text.Parsec.Language (emptyDef)
import Text.Parsec.String (Parser)
import Text.Parsec.Token (charLiteral, makeTokenParser)

quoted :: Parser Char
quoted = charLiteral (makeTokenParser emptyDef) <* eof

main :: IO ()
main = do
    let readCharacter c = parse quoted "" ['\'', c, '\'']
    case (readCharacter '\025', readCharacter '\026', readCharacter '\027') of
        (Left _, Left _, Right '\027') -> putStrLn "rejected character U+001A"
        (Left _, Right '\026', Right '\027') -> putStrLn "accepted character U+001A" >> exitFailure
        observed -> print observed >> exitFailure
