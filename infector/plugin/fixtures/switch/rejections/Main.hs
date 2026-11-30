module Main (main) where

import OtherFile (afterPragma, beforePragma)
import RightSection (leftSection, rightSection)
import SameFile (beforeOwnPragmas, beyondFile, shiftedText)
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
        , "before own pragmas: " <> show (beforeOwnPragmas 7)
        , "beyond file: " <> show (beyondFile 7)
        , "shifted text: " <> show (shiftedText 7)
        ]
