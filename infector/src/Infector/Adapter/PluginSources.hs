{-# LANGUAGE TemplateHaskell #-}

-- | Embed the plugin at CLI build time so an installed executable can provision it offline.
module Infector.Adapter.PluginSources (embedPluginSources) where

import Data.ByteString.Char8 qualified as Bytes
import Language.Haskell.TH.Syntax (Exp, Q, addDependentFile, lift, runIO)
import System.Directory (doesDirectoryExist, listDirectory, makeAbsolute)
import System.FilePath (takeExtension, (</>))

embedPluginSources :: Q Exp
embedPluginSources = do
    paths <- runIO $ ("infector-plugin.cabal" :) . concat <$> traverse sources ["src", "protocol", "ghc-api"]
    files <- traverse embed paths
    [|[(path, Bytes.pack bytes) | (path, bytes) <- $(lift files)]|]
  where
    embed :: FilePath -> Q (FilePath, String)
    embed path = do
        absolute <- runIO (makeAbsolute ("plugin" </> path))
        addDependentFile absolute
        (path,) . Bytes.unpack <$> runIO (Bytes.readFile absolute)

    sources :: FilePath -> IO [FilePath]
    sources directory = concat <$> (traverse visit =<< listDirectory ("plugin" </> directory))
      where
        visit entry = do
            let path = directory </> entry
            branch <- doesDirectoryExist ("plugin" </> path)
            if branch then sources path else pure [path | takeExtension path `elem` [".hs", ".inc"]]
