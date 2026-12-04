module Main (main) where

import Control.Monad (unless)
import System.Exit (die, exitFailure)
import Text.Parsec (ParseError, getPosition, parse, sourceColumn, string)

columnAfter :: String -> Either ParseError Int
columnAfter input = parse (string input *> (sourceColumn <$> getPosition)) "tabs" input

main :: IO ()
main = do
    columns <- either (die . show) pure (traverse columnAfter ["\t", "a\t", "abcdefgh\t", "\t\t"])
    putStrLn ("tab columns: " <> show columns)
    unless (columns == [9, 9, 17, 17]) exitFailure
