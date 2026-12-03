module Main (main) where

import HiddenNegation (hiddenTight)
import Lexical (joined, lineEnd, spaced, tabbed, tight, tightSection)
import Literals (spacedLiteral, tightLiteral)
import CarriageLiterals (carriageLiteral)
import CarriageReturn (carriage)
import LiteralSections (literalLeft, literalTight)
import Plain (plainLiteral, plainTight)
import Sections (spacedSection, tightLeft, tightMinus)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "spaced: " <> show (spaced 3 4)
        , "line end: " <> show (lineEnd 3 4)
        , "tabbed: " <> show (tabbed 3 4)
        , "spaced literal: " <> show (spacedLiteral 3)
        , "plain tight: " <> show (plainTight 3 4)
        , "plain literal: " <> show (plainLiteral 3)
        , "tight: " <> show (tight 3 4)
        , "joined: " <> show (joined 3 4)
        , "tight section: " <> show (tightSection [1, 2])
        , "tight literal: " <> show (tightLiteral 3)
        , "hidden tight: " <> show (hiddenTight 3 4)
        , "spaced section: " <> show (spacedSection [1, 2])
        , "tight left: " <> show (tightLeft [1, 2])
        , "tight minus: " <> show (tightMinus 3 4)
        , "literal left: " <> show (literalLeft [1, 2])
        , "literal tight: " <> show (literalTight 3 4)
        , "carriage: " <> show (carriage 3 4)
        , "carriage literal: " <> show (carriageLiteral 3)
        ]
