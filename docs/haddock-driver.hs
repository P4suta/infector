#!/usr/bin/env runghc
{-# LANGUAGE CPP #-}

-- | Answer Cabal's configuration queries before building the documentation renderer.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitWith)
import System.FilePath (takeDirectory, (</>))
import System.Process (rawSystem)

main :: IO ()
main = do
    args <- getArgs
    let renderer = takeDirectory __FILE__ </> "haddock-links.hs"
    case args of
        [flag]
            | flag `elem` ["-V", "--version", "--ghc-version", "--interface-version", "--compatible-interface-versions", "--print-ghc-path", "--print-ghc-libdir", "--help"] ->
                rawSystem "haddock" args >>= exitWith
        _ -> rawSystem "cabal" (["run", "-v0", renderer, "--"] <> args) >>= exitWith
