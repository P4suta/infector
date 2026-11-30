-- | What a Template Haskell splice asks the GHC that compiles this suite.
module Harness.FindLibDir (runningLibDir) where

import System.Environment (getArgs)

{- | The last @-B@ argument of the running GHC process, which names its library directory, when it has one.
The installed @ghc@ wrapper always passes one, also under cabal.
-}
runningLibDir :: IO (Maybe FilePath)
runningLibDir = do
    arguments <- getArgs
    pure $ case reverse [directory | '-' : 'B' : directory <- arguments, not (null directory)] of
        latest : _ -> Just latest
        [] -> Nothing
