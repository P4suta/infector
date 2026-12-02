module Main (main) where

import qualified Bom
import NonAscii (m1, m3, m4, m5)
import Tabs (t1, t3, t5, t6)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "t1: " <> show (t1 1 2)
        , "t3: " <> show (t3 3 4)
        , "t5: " <> show (t5 5 6)
        , "t6: " <> show (t6 7 8)
        , "marked: " <> show (Bom.f 1)
        , "m1: " <> show (m1 1)
        , "m3: " <> show (m3 2)
        , "m4: " <> show (m4 3)
        , "m5: " <> show (m5 4)
        ]
