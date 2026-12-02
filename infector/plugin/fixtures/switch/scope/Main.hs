module Main (main) where

import Both (bothSum)
import DashField (dashSum)
import Hidden (hiddenSum)
import HiddenPlus (hiddenDifference)
import Imported (importedSum)
import Listed (listedSum)
import NoPrelude (noPreludeSum)
import NoSelector (quietSum)
import Own (ownSum)
import Qualified (qualifiedSum)
import Reexported (reexportedSum)
import Selector (selectorSum)
import SelectorUser (selectorUserSum)
import RightHidden (hiddenSection)
import ShadowedHidden (shadowedHidden)

main :: IO ()
main =
    mapM_
        putStrLn
        [ "listed: " <> show (listedSum 3 4)
        , "reexported: " <> show (reexportedSum 3 4)
        , "hidden: " <> show (hiddenSum 3 4)
        , "own: " <> show (ownSum 3 4)
        , "imported: " <> show (importedSum 3 4)
        , "both: " <> show (bothSum 3 4)
        , "no prelude: " <> show (noPreludeSum 3 4)
        , "qualified: " <> show (qualifiedSum 3 4)
        , "hidden section: " <> show (hiddenSection [1, 2])
        , "shadowed hidden: " <> show (shadowedHidden max 3 4)
        , "hidden plus: " <> show (hiddenDifference 3 4)
        , "selector: " <> show (selectorSum 3 4)
        , "selector user: " <> show (selectorUserSum 3 4)
        , "dash field: " <> show (dashSum 3 4)
        , "no selector: " <> show (quietSum 3 4)
        ]
