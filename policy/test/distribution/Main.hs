{-# LANGUAGE LambdaCase #-}

-- | Exercise the source archives and the installation command that a Cabal user receives.
module Main (main) where

import Control.Monad (filterM, forM_)
import Data.ByteString qualified as Bytes
import Data.List (isInfixOf, isPrefixOf)
import Data.Text qualified as Text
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
        packageWith description =
            filterM (\p -> doesFileExist (sources </> p </> description)) packages >>= \case
                [directory] -> pure directory
                found -> fail ("expected one archive containing " <> description <> ", found " <> show found)
    cliPackage <- packageWith "infector.cabal"
    pluginPackage <- packageWith "infector-plugin.cabal"
    writeFile (sources </> "cabal.project") (unlines ("packages:" : map ("  " <>) packages))
    defaultMain $
        testGroup
            "source distributions"
            [ testCase "installing from the checkout exposes the public CLI" $
                installCli root (scratch </> "checkout-bin")
            , testCase "both archives carry the license texts and instructions" $
                forM_ packages $ \packageDir ->
                    forM_ ["LICENSE-APACHE", "LICENSE-MIT", "README.md", "docs/README.md"] $ \file -> do
                        expected <- Bytes.readFile (root </> file)
                        actual <- Bytes.readFile (sources </> packageDir </> file)
                        assertEqual (packageDir </> file) expected actual
            , testCase "both archives preserve their tracked fixtures byte for byte" $
                forM_ [("infector", cliPackage, ["fixtures", "plugin/fixtures/contract"]), ("infector/plugin", pluginPackage, ["fixtures"])] $ \(checkout, archive, paths) -> do
                    let directory = root </> checkout
                    (status, output, errors) <- readCreateProcessWithExitCode (proc "git" (["ls-files", "-z", "--"] <> paths)){cwd = Just directory} ""
                    assertEqual errors ExitSuccess status
                    let files = filter (not . null) (map Text.unpack (Text.split (== '\0') (Text.pack output)))
                    assertBool ("no tracked fixtures in " <> directory) (not (null files))
                    forM_ files $ \file -> do
                        expected <- Bytes.readFile (directory </> file)
                        actual <- Bytes.readFile (sources </> archive </> file)
                        assertEqual file expected actual
            , testCase "the CLI archive alone detects the missing boundary assertion" $ do
                let bin = scratch </> "archive-bin"
                    project = scratch </> "consumer"
                    cache = scratch </> "cache"
                    standalone = scratch </> cliPackage
                    mutant = "3675ea67442a428a"
                callProcess "tar" ["-xzf", archives </> cliPackage <> ".tar.gz", "-C", scratch]
                installCli standalone bin
                callProcess "cp" ["-R", standalone </> "fixtures/e2e/eligibility", project]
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
            , testCase "a separate Cabal package imports both libraries and runs a campaign" $ do
                let consumer = scratch </> "library-consumer"
                    target = scratch </> "library-target"
                createDirectory consumer
                callProcess "cp" ["-R", sources </> cliPackage </> "fixtures/e2e/eligibility", target]
                writeFile (consumer </> "cabal.project") (unlines ("packages: ." : ["  ../archives/" <> archive | archive <- tarballs]))
                writeFile (consumer </> "infector-consumer.cabal") $
                    unlines
                        [ "cabal-version: 3.0"
                        , "name: infector-consumer"
                        , "version: 0"
                        , "test-suite verdicts"
                        , "  type: exitcode-stdio-1.0"
                        , "  main-is: Main.hs"
                        , "  default-language: Haskell2010"
                        , "  build-depends: base, containers, directory, filepath, infector, infector-plugin"
                        , "  build-tool-depends: infector:infector"
                        ]
                writeFile (consumer </> "Main.hs") $
                    unlines
                        [ "module Main (main) where"
                        , "import Control.Monad (unless, when)"
                        , "import qualified Data.Map.Strict as Map"
                        , "import Infector.Adapter.CampaignInterpreter (interpretProject)"
                        , "import Infector.Core.CommandLine (RunOptions(..))"
                        , "import Infector.Core.Pipeline (RunOutcome(CampaignCompleted))"
                        , "import Infector.Core.Result"
                        , "import Infector.Core.RunCampaign (runCampaignWithWrapper)"
                        , "import Infector.Plugin (plugin)"
                        , "import System.Directory (findExecutable, makeAbsolute, withCurrentDirectory)"
                        , "import System.Environment (lookupEnv)"
                        , "import System.FilePath (searchPathSeparator)"
                        , "main :: IO ()"
                        , "main = do"
                        , "  capture <- lookupEnv \"INFECTOR_CAPTURE_DIR\""
                        , "  when (capture /= Nothing) (fail \"Cabal invoked the consuming application as its test wrapper\")"
                        , "  plugin `seq` mapM_ check [(Failed, Witnessed, Killed), (Passed, Witnessed, Survived), (Failed, Unwitnessed, NotActivated)]"
                        , "  wrapper <- findExecutable \"infector\" >>= maybe (fail \"missing infector build tool\") makeAbsolute"
                        , "  let options = RunOptions Nothing Nothing Nothing Nothing []"
                        , "  result <- withCurrentDirectory " <> show target <> " $ interpretProject (runCampaignWithWrapper wrapper searchPathSeparator options)"
                        , "  case result of"
                        , "    Right (CampaignCompleted counts _) | summaryCount Survived counts == 1 && summaryCount Killed counts == 1 -> pure ()"
                        , "    _ -> fail (show result)"
                        , "  where check (ending, witness, expected) = do"
                        , "          let observed = Map.singleton \"suite\" (Just (RunObservation ending witness))"
                        , "          unless (classifyMutant observed == Decided expected) (fail (show expected))"
                        ]
                cabalAt consumer ["test", "infector-consumer:test:verdicts", "--test-show-details=failures"]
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
