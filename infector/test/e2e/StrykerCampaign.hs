{-# LANGUAGE OverloadedStrings #-}

module StrykerCampaign (strykerTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.Text qualified as Text
import System.Directory (createDirectoryLink, doesDirectoryExist)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath (takeDirectory, (</>))
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase, (@?=))

strykerTests :: TestTree
strykerTests =
    testCase "rejects a Stryker destination shared through a directory alias before running Cabal" $
        withEligibility $ \project run -> do
            let alias = project </> "linked"
            createDirectoryLink (takeDirectory project) alias
            (result, _) <- run ["--report", "stryker=linked/report.json"]
            assertEqual (describeRun result) (ExitFailure 64) (runExitCode result)
            assertBool (describeRun result) ("same report destination" `Text.isInfixOf` runStandardError result)
            doesDirectoryExist (project </> "dist-infector") >>= (@?= False)
