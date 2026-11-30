{-# LANGUAGE OverloadedStrings #-}

-- | The adapter that discovers targets, runs a gate's tools, and returns the verdict.
module Infector.Policy.Run (runGate) where

import Data.List (sort)
import Infector.Policy.Gate (
    Diagnostic (Diagnostic),
    Discovery (Absent, Present),
    Environment (repositoryRoot),
    Gate,
    Rejection (Findings),
    Target (targetPath),
    Verdict (Rejected),
    plan,
 )
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, pathIsSymbolicLink)
import System.FilePath ((</>))

-- | Runs a gate over targets and returns every failure, including a missing tool or target, as a 'Verdict'.
runGate :: Environment -> Gate -> [Target] -> IO Verdict
runGate environment gate targets = do
    discoveries <- traverse (discover environment) targets
    pure $ case plan environment gate discoveries of
        Left rejection -> Rejected rejection
        Right _ -> Rejected (Findings (Diagnostic "infector-policy: running tools is a stub"))

-- | Lists the files of a target, resolved against the repository root unless absolute.
discover :: Environment -> Target -> IO Discovery
discover environment target = do
    let location = repositoryRoot environment </> targetPath target
    isDirectory <- doesDirectoryExist location
    isFile <- doesFileExist location
    case (isDirectory, isFile) of
        (True, _) -> Present target . map (targetPath target </>) <$> filesBelow location
        (False, True) -> pure (Present target [targetPath target])
        (False, False) -> pure (Absent target)

-- | The files below a directory, relative to it and in a stable order, skipping linked directories so that a link cycle cannot recur.
filesBelow :: FilePath -> IO [FilePath]
filesBelow directory = do
    entries <- sort <$> listDirectory directory
    concat <$> traverse visit entries
  where
    visit :: FilePath -> IO [FilePath]
    visit entry = do
        let path = directory </> entry
        isDirectory <- doesDirectoryExist path
        isLink <- pathIsSymbolicLink path
        case (isDirectory, isLink) of
            (True, True) -> pure []
            (True, False) -> map (entry </>) <$> filesBelow path
            (False, _) -> pure [entry]
