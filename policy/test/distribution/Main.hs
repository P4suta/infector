{-# LANGUAGE LambdaCase #-}

-- | Exercise the source archives and the installation command that a Cabal user receives.
module Main (main) where

import Control.Monad (filterM, forM_)
import Data.ByteString qualified as Bytes
import Data.List (isInfixOf, isPrefixOf)
import System.Directory (canonicalizePath, createDirectory, doesFileExist, getCurrentDirectory, listDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (dropExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (cwd, env), callProcess, proc, readCreateProcessWithExitCode, waitForProcess, withCreateProcess)
import Test.Tasty (defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

main :: IO ()
main = withSystemTempDirectory "infector-distribution" $ \temporary -> do
    root <- getCurrentDirectory
    scratch <- canonicalizePath temporary
    let archives = scratch </> "archives"
        sources = scratch </> "sources"
    createDirectory archives
    createDirectory sources
    callProcess "cabal" ["sdist", "infector", "infector-plugin", "--output-directory=" <> archives]
    tarballs <- listDirectory archives
    forM_ tarballs $ \archive -> callProcess "tar" ["-xzf", archives </> archive, "-C", sources]
    let packages = map (dropExtension . dropExtension) tarballs
    cliPackage <-
        filterM (\p -> doesFileExist (sources </> p </> "infector.cabal")) packages >>= \case
            [directory] -> pure directory
            found -> fail ("expected one CLI source archive, found " <> show found)
    writeFile (sources </> "cabal.project") (unlines ("packages:" : map ("  " <>) packages))
    defaultMain $
        testGroup
            "source distributions"
            [ testCase "installing from the checkout exposes the public CLI" $
                installCli root (scratch </> "checkout-bin")
            , testCase "both archives carry the license texts and instructions" $
                forM_ packages $ \packageDir ->
                    forM_ ["LICENSE-APACHE", "LICENSE-MIT", "README.md"] $ \file -> do
                        expected <- Bytes.readFile (root </> file)
                        actual <- Bytes.readFile (sources </> packageDir </> file)
                        assertEqual (packageDir </> file) expected actual
            , testCase "the installed CLI detects the missing boundary assertion" $ do
                let bin = scratch </> "archive-bin"
                    project = scratch </> "consumer"
                    cache = scratch </> "cache"
                    mutant = "3675ea67442a428a"
                installCli sources bin
                callProcess "cp" ["-R", sources </> cliPackage </> "fixtures/e2e/eligibility", project]
                createDirectory cache
                inherited <- getEnvironment
                let environment = ("XDG_CACHE_HOME", cache) : [(key, value) | (key, value) <- inherited, key /= "XDG_CACHE_HOME", not ("INFECTOR_" `isPrefixOf` key)]
                    campaign = (proc (bin </> "infector") ["run", "--mutant", mutant]){cwd = Just project, env = Just environment}
                    checkCampaign code verdict = do
                        (status, output, errors) <- readCreateProcessWithExitCode campaign ""
                        let transcript = output <> errors
                        assertEqual transcript code status
                        assertBool transcript ((verdict <> " " <> mutant) `isInfixOf` transcript)
                checkCampaign (ExitFailure 1) "survived"
                writeFile (project </> "test/Main.hs") (unlines ["module Main (main) where", "import Control.Monad (unless)", "import Eligibility (eligible)", "import System.Exit (exitFailure)", "main :: IO ()", "main = unless (not (eligible 17 18) && eligible 18 18 && eligible 19 18) exitFailure"])
                checkCampaign ExitSuccess "killed"
            , testCase "the shipped CLI and plugin pass their Cabal test suites" $ do
                let options = ["--enable-tests", "--builddir=" <> (scratch </> "tests-build")]
                cabalAt sources (["build", "all"] <> options)
                cabalAt sources (["test", "all", "--test-show-details=failures"] <> options)
            ]

installCli :: FilePath -> FilePath -> IO ()
installCli directory destination = do
    createDirectory destination
    cabalAt directory ["install", "infector:exe:infector", "--installdir=" <> destination, "--install-method=copy"]
    contents <- listDirectory destination
    assertEqual "installed commands" ["infector"] contents

cabalAt :: FilePath -> [String] -> IO ()
cabalAt directory arguments =
    withCreateProcess (proc "cabal" arguments){cwd = Just directory} $ \_ _ _ child ->
        assertEqual (unwords ("cabal" : arguments)) ExitSuccess =<< waitForProcess child
