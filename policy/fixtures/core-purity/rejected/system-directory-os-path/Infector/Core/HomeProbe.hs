module Infector.Core.HomeProbe (homeIsDirectory) where

import System.Directory.OsPath (doesDirectoryExist, getHomeDirectory)

homeIsDirectory :: IO Bool
homeIsDirectory = getHomeDirectory >>= doesDirectoryExist
