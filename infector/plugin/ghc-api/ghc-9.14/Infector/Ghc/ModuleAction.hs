{-# LANGUAGE DerivingStrategies #-}

-- | What the plugin does with each module that GHC compiles, decided from values that the plugin gathered beforehand.
module Infector.Ghc.ModuleAction (
    PluginFailure (..),
    renderPluginFailure,
    sessionFileOption,
    sessionFromFile,
) where

import Control.Exception (IOException, displayException)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Infector.Protocol.Session (Session, SessionDecodeFailure, decodeSession)

-- | Why the plugin stops the compilation: it can't read its instructions or write its record.
type PluginFailure :: Type
data PluginFailure
    = -- | The plugin received these options instead of exactly one, the path of the session file.
      WrongOptionCount [String]
    | -- | Reading the session file at this path failed with this exception.
      UnreadableSession FilePath IOException
    | -- | The bytes of the session file at this path don't decode for this reason.
      UndecodableSession FilePath SessionDecodeFailure
    deriving stock (Show)

-- | The message of the error that stops the compilation, which starts with @infector:@ and names the file at fault.
renderPluginFailure :: PluginFailure -> String
renderPluginFailure failure =
    "infector: " <> case failure of
        WrongOptionCount options -> "expected exactly one plugin option, the path of the session file, but received " <> show (length options) <> ": " <> show options
        UnreadableSession path exception -> "can't read the session file " <> path <> ": " <> displayException exception
        UndecodableSession path reason -> "can't decode the session file " <> path <> ": " <> show reason

-- | The path of the session file, which is the plugin's only option.
sessionFileOption :: [String] -> Either PluginFailure FilePath
sessionFileOption options = case options of
    [path] -> Right path
    _ -> Left (WrongOptionCount options)

-- | The session that the bytes read from the session file at this path hold.
sessionFromFile :: FilePath -> ByteString -> Either PluginFailure Session
sessionFromFile path bytes = first (UndecodableSession path) (decodeSession bytes)
