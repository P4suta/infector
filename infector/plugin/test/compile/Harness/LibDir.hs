{-# LANGUAGE TemplateHaskell #-}

-- | The library directory of the GHC that compiled this suite, which the in-process sessions must use.
module Harness.LibDir (checkedLibDir) where

import Control.Exception (throwIO)
import Control.Monad (filterM)
import GHC.Settings.Config (cProjectUnitId)
import Harness.FindLibDir (runningLibDir)
import Harness.Refusal (HarnessRefusal (LibDirMismatch, NoRecordedLibDir))
import Language.Haskell.TH.Syntax (lift, runIO)
import System.Directory (doesFileExist)
import System.FilePath ((<.>), (</>))

-- | The directory that the compiling GHC named with its last @-B@ argument.
recordedLibDir :: Maybe FilePath
recordedLibDir = $(runIO runningLibDir >>= lift)

{- | The recorded directory, after a check that it holds GHC's @settings@ and the package database entry of the linked @ghc@ library.
Throws a 'HarnessRefusal' that names the directory and the missing files otherwise.
-}
checkedLibDir :: IO FilePath
checkedLibDir = case recordedLibDir of
    Nothing -> throwIO NoRecordedLibDir
    Just directory -> do
        let required = [directory </> "settings", directory </> "package.conf.d" </> cProjectUnitId <.> "conf"]
        missing <- filterM (fmap not . doesFileExist) required
        if null missing then pure directory else throwIO (LibDirMismatch directory cProjectUnitId missing)
