module Main (main) where

import HiddenNegation (hiddenTight)
import Lexical (joined, lineEnd, spaced, tabbed, tight, tightSection)
import Literals (spacedLiteral, tightLiteral)
import Plain (plainLiteral, plainTight)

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
        ]
