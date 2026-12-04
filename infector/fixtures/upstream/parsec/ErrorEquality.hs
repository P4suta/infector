module Main (main) where

import Control.Monad (unless)
import System.Exit (exitFailure)
import Text.Parsec.Error (Message (Message), ParseError, newErrorMessage)
import Text.Parsec.Pos (newPos)

main :: IO ()
main = do
    let reference = at 1 "digit"
        equal = [reference == at line message | line <- [1, 2], message <- ["digit", "letter"]]
    putStrLn ("error equality: " ++ show equal)
    unless (equal == [True, False, False, False]) exitFailure
  where
    at :: Int -> String -> ParseError
    at line message = newErrorMessage (Message message) (newPos "input" line 1)
