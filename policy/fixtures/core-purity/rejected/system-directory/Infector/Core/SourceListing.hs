module Infector.Core.SourceListing (sources) where

import System.Directory (listDirectory)

sources :: FilePath -> IO [FilePath]
sources = listDirectory
