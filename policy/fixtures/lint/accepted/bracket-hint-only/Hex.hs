module Hex (hexDigit) where

import Data.Char (isDigit)

hexDigit :: Char -> Bool
hexDigit character = isDigit character || ('a' <= character && character <= 'f')
