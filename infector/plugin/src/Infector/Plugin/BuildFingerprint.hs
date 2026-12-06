{-# LANGUAGE TemplateHaskell #-}

-- | The Template Haskell splice that computes the plugin's build fingerprint while the public library compiles.
module Infector.Plugin.BuildFingerprint (buildFingerprint) where

import Data.ByteString qualified as ByteString
import Data.Foldable (traverse_)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Word (Word64)
import GHC.Fingerprint (Fingerprint (Fingerprint))
import Infector.Protocol.Digest (Digest, fingerprintDigest, renderDigest)
import Infector.Protocol.SourceTree (sourceTreeDigest)
import Language.Haskell.TH.Syntax (Exp, Q, addDependentFile, lift, runIO)
import Numeric (readHex)
import System.Directory (doesDirectoryExist, listDirectory, makeAbsolute)
import System.FilePath (takeExtension)

{- | An expression of type 'Digest' that holds 'sourceTreeDigest' of @infector-plugin.cabal@ and of every file with an extension of @.hs@ or @.inc@ below @src@, @protocol@, and @ghc-api@.
The splice reads each file by its path relative to GHC's working directory, which cabal sets to the package directory.
It registers each file as a dependency, so GHC compiles the splicing module again after any of them changes.
-}
buildFingerprint :: Q Exp
buildFingerprint = do
    paths <- runIO (("infector-plugin.cabal" :) . concat <$> traverse sourcesBelow ["src", "protocol", "ghc-api"])
    traverse_ (\path -> addDependentFile =<< runIO (makeAbsolute path)) paths
    files <- runIO (traverse (\path -> (,) (Text.pack path) <$> ByteString.readFile path) paths)
    word <- fingerprintWord (sourceTreeDigest (Map.fromList files))
    [|fingerprintDigest (Fingerprint $(lift word) 0)|]

-- | Every file with an extension of @.hs@ or @.inc@ below the directory, each named by its path with @/@ between its directories.
sourcesBelow :: FilePath -> IO [FilePath]
sourcesBelow directory = concat <$> (traverse visit =<< listDirectory directory)
  where
    visit :: FilePath -> IO [FilePath]
    visit entry = do
        let path = directory <> "/" <> entry
        isDirectory <- doesDirectoryExist path
        if isDirectory then sourcesBelow path else pure [path | takeExtension entry `elem` [".hs", ".inc"]]

-- | The first word of the fingerprints whose digest is this digest, which the splice writes as a literal because a 'Digest' has no literal of its own.
fingerprintWord :: Digest -> Q Word64
fingerprintWord digest = case [word | (word, "") <- readHex (Text.unpack (renderDigest digest)), fingerprintDigest (Fingerprint word 0) == digest] of
    [word] -> pure word
    _ -> fail ("infector-plugin: no fingerprint word has the digest " <> Text.unpack (renderDigest digest))
