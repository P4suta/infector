{-# LANGUAGE DerivingStrategies #-}

{- | A helper plugin that changes a module's source file on disk after GHC hashed it and before the type checker runs.
A session registers it before the plugin under test, so that the plugin finds the file changed when it reads the file again.
-}
module Harness.SourceChange (
    SourceChange (..),
    changingSource,
) where

import Control.Monad (when)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.Kind (Type)
import GHC (moduleNameString)
import GHC.Driver.Plugins (Plugin (parsedResultAction), defaultPlugin)
import GHC.Unit.Module.Location (ml_hs_file)
import GHC.Unit.Module.ModSummary (ModSummary (ms_location), ms_mod_name)
import System.Directory (removeFile)

-- | What the helper does to the source file.
type SourceChange :: Type
data SourceChange
    = -- | Removes the file, so that reading it again fails.
      RemoveSource
    | -- | Appends these bytes to the file, so that the digest of its bytes no longer equals the source hash.
      AppendToSource ByteString
    deriving stock (Show)

{- | A plugin that applies the change to the source file of the module with this name in its action on the parsed module.
GHC has hashed the file by then, and the type checker hasn't run yet.
-}
changingSource :: String -> SourceChange -> Plugin
changingSource name change =
    defaultPlugin
        { parsedResultAction = \_ summary parsed -> do
            when (moduleNameString (ms_mod_name summary) == name) $
                liftIO (for_ (ml_hs_file (ms_location summary)) apply)
            pure parsed
        }
  where
    apply :: FilePath -> IO ()
    apply path = case change of
        RemoveSource -> removeFile path
        AppendToSource bytes -> ByteString.appendFile path bytes
