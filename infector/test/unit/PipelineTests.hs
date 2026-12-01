{-# LANGUAGE OverloadedStrings #-}

-- | The decisions that the adapter of @infector run@ would otherwise make on its own.
module PipelineTests (pipelineTests) where

import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Core.CabalInvocation (CabalTestRequest (CabalTestRequest, requestBuildDirectory, requestExtraArguments, requestPluginPackageDb, requestPluginUnitId, requestSessionFile, requestTestWrapper))
import Infector.Core.CampaignFailure (CampaignFailure (UnexpectedCaptureEntry))
import Infector.Core.CaptureWrapper (unnamedFailureMarker)
import Infector.Core.CommandLine (ReportRequest (JsonReport), RunOptions (RunOptions))
import Infector.Core.Pipeline (CaptureEntries (CaptureEntries), cabalRequest, captureEntries)
import Infector.Protocol.Session (sessionDigest, sessionFileName)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

pipelineTests :: TestTree
pipelineTests =
    testGroup
        "pipeline"
        [ testGroup
            "capture directory"
            [ testCase "sorts the capture files and the failure markers, the fixed marker included" $
                captureEntries ["fedcba9876543210.failure", unnamedFailureMarker, "fedcba9876543210.json", "0123456789abcdef.json"]
                    @?= Right (CaptureEntries ["0123456789abcdef.json", "fedcba9876543210.json"] ["fedcba9876543210.failure", unnamedFailureMarker])
            , testCase "gives no entry for an empty directory" $
                captureEntries [] @?= Right (CaptureEntries [] [])
            , testCase "refuses a wrapper's leftover temporary file" $
                captureEntries ["0123456789abcdef.json", ".0123456789abcdef.json4242.tmp"] @?= Left (UnexpectedCaptureEntry ".0123456789abcdef.json4242.tmp")
            , testCase "refuses names that only resemble a capture or a marker, naming the first in ascending order" $
                [captureEntries [name] | name <- strays] @?= [Left (UnexpectedCaptureEntry name) | name <- strays]
            , testCase "names the first unexpected name in ascending order" $
                captureEntries ["notes", "0123456789abcdef.json", "README"] @?= Left (UnexpectedCaptureEntry "README")
            ]
        , testCase "asks cabal for the workspace's build directory and session file, the options' plugin, and infector as the test wrapper" $
            cabalRequest (RunOptions "/work/plugin-db" (UnitId "infector-plugin-0-inplace") [JsonReport "/work/report.json"]) "/work/layout" (sessionDigest "session") "/work/bin/infector"
                @?= CabalTestRequest
                    { requestBuildDirectory = "/work/layout/dist-infector"
                    , requestPluginPackageDb = "/work/plugin-db"
                    , requestPluginUnitId = UnitId "infector-plugin-0-inplace"
                    , requestSessionFile = "/work/layout/dist-infector/infector/sessions/" <> sessionFileName (sessionDigest "session")
                    , requestTestWrapper = "/work/bin/infector"
                    , requestExtraArguments = []
                    }
        ]
  where
    strays :: [FilePath]
    strays = ["0123456789ABCDEF.json", "0123456789abcde.json", "0123456789abcdef.JSON", "0123456789abcdef.failure.tmp", "missing-salt.failure", "0123456789abcdef"]
