module Main (main) where

import Control.Monad (unless)
import Eligibility (eligible)
import System.Exit (exitFailure)

main :: IO ()
main = unless (not (eligible 17 18) && eligible 19 18) exitFailure
