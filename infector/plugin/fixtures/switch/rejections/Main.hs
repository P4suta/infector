module Main (main) where

import OtherFile (afterPragma, beforePragma)
import RightSection (leftSection, rightSection)
import TextMismatch (plainUse, prefixUse, qualifiedUse)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "prefix use: " <> show (prefixUse 3 2)
        , "qualified use: " <> show (qualifiedUse 3 2)
        , "plain use: " <> show (plainUse 3 2)
        , "right section: " <> show (rightSection [1, 2])
        , "left section: " <> show (leftSection [1, 2])
        , "before pragma: " <> show (beforePragma 7)
        , "after pragma: " <> show (afterPragma 7)
        ]
