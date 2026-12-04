module Main (main) where

import Prelude
import qualified Prelude as P

data Options = Options {sensitive :: Bool}

readFlag :: Bool -> Char
readFlag True = 't'
readFlag False = 'f'

base :: Options
base = Options {sensitive = True}

relaxed :: Options -> Options
relaxed options = options {sensitive = P.False}

main :: IO ()
main = print (map (readFlag . sensitive) [base, relaxed base])
