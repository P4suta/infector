module BundledCampaign (bundledTests) where

import CapturedRun (CapturedRun (runExitCode), describeRun, runCaptured)
import Data.List (isPrefixOf)
import FixtureTree (copyFixture)
import System.Directory (canonicalizePath, findExecutable, makeAbsolute)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

bundledTests :: TestTree
bundledTests =
    testGroup
        "bundled plugin"
        [ testCase "builds the bundled plugin without configuration" $
            withSystemTempDirectory "infector-bundled" $ \temporary -> do
                scratch <- canonicalizePath temporary
                let project = scratch </> "project"
                copyFixture ("fixtures" </> "e2e" </> "plain") project
                infector <- findExecutable "infector" >>= maybe (assertFailure "missing infector executable") makeAbsolute
                inherited <- filter (\(name, _) -> name /= "XDG_CACHE_HOME" && not ("INFECTOR_" `isPrefixOf` name)) <$> getEnvironment
                run <- runCaptured project infector ["run"] (("XDG_CACHE_HOME", scratch </> "cache") : inherited)
                assertEqual (describeRun run) (ExitFailure 1) (runExitCode run)
        ]
