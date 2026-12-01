module Exponent (exactValue) where

import Text.Read.Lex (Lexeme (Number))
import Text.Read.Lex qualified as Lex

exactValue :: Lexeme -> Maybe Rational
exactValue (Number number) = Just (Lex.numberToRational number)
exactValue _ = Nothing
