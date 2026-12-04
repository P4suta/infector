module Main (main) where

import Control.Monad (unless)
import Data.Either (isRight)
import Text.Parsec (eof, parse)
import Text.Parsec.Language (LanguageDef, emptyDef, javaStyle)
import Text.Parsec.Token (makeTokenParser, reserved)

accepts :: LanguageDef () -> String -> Bool
accepts language = isRight . parse (reserved (makeTokenParser language) "class" <* eof) ""

main :: IO ()
main = do
    let inputs = ["class", "CLASS", "className"]
        observed = (map (accepts emptyDef) inputs, map (accepts javaStyle) inputs)
    putStrLn ("reserved word case: " <> show observed)
    unless (observed == ([True, False, False], [True, True, False])) (fail "unexpected reserved word case")
