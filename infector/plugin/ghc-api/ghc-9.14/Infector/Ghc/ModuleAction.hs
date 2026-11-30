{-# LANGUAGE DerivingStrategies #-}

-- | What the plugin does with each module that GHC compiles, decided from values that the plugin gathered beforehand.
module Infector.Ghc.ModuleAction (
    PluginFailure (..),
    renderPluginFailure,
    sessionFileOption,
) where

import Control.Exception (IOException, displayException)
import Data.Kind (Type)

-- | Why the plugin stops the compilation: it can't read its instructions or write its record.
type PluginFailure :: Type
data PluginFailure
    = -- | The plugin received these options instead of exactly one, the path of the session file.
      WrongOptionCount [String]
    | -- | Reading the session file at this path failed with this exception.
      UnreadableSession FilePath IOException
    deriving stock (Show)

-- | The message of the error that stops the compilation, which starts with @infector:@ and names the file at fault.
renderPluginFailure :: PluginFailure -> String
renderPluginFailure failure =
    "infector: " <> case failure of
        WrongOptionCount options -> "expected exactly one plugin option, the path of the session file, but received " <> show (length options) <> ": " <> show options
        UnreadableSession path exception -> "can't read the session file " <> path <> ": " <> displayException exception

-- | The path of the session file, which is the plugin's only option.
sessionFileOption :: [String] -> Either PluginFailure FilePath
sessionFileOption options = case options of
    [path] -> Right path
    _ -> Left (WrongOptionCount options)
