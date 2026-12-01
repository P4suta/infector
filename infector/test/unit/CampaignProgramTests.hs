{-# LANGUAGE OverloadedStrings #-}

-- | The requests of the campaign program and the fixed line of each request whose failure ends the run.
module CampaignProgramTests (campaignProgramTests) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Infector.Core.CampaignProgram (
    Step (
        CanonicalPath,
        CanonicalWorkingDirectory,
        DirectoryEntries,
        EnvironmentEntries,
        ExecutablePath,
        ExistingRegularFiles,
        MakeDirectories,
        MakeNewDirectory,
        RandomBytes,
        ReadFileBytes,
        RegularFilesBelow,
        RegularFilesIn,
        RemoveRuns,
        RunCabal,
        RunSuite,
        WriteFileAtomically
    ),
    abortLine,
 )
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.SuiteRun (SuiteRun (SuiteRun))
import Infector.Protocol.Digest (parseDigest)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

campaignProgramTests :: TestTree
campaignProgramTests =
    testGroup
        "campaign program"
        [ testCase "names a fixed line for each request whose failure ends the run, and none for a request that answers its failure" $ do
            run <- either (assertFailure . show) (pure . RunId) (parseDigest "0123456789abcdef")
            [abortLine step | (step, _) <- requests run] @?= [line | (_, line) <- requests run]
        ]
  where
    -- One request of each kind, with the line that its failure gives.
    requests :: RunId -> [(Step (), Maybe Text)]
    requests run =
        [ (CanonicalWorkingDirectory (const ()), Just "infector: can't resolve the working directory")
        , (RegularFilesIn "/work/layout" (const ()), Just "infector: can't list the regular files in /work/layout")
        , (RegularFilesIn "/work/a\nb" (const ()), Just "infector: can't list the regular files in /work/a<U+000A>b")
        , (ReadFileBytes "/work/layout/layout.cabal" (const ()), Nothing)
        , (ExistingRegularFiles "/work/layout" ["src/Layout.hs"] (const ()), Just "infector: can't check which source files exist below /work/layout")
        , (CanonicalPath "/work/layout/src/Layout.hs" (const ()), Just "infector: can't resolve the canonical path of /work/layout/src/Layout.hs")
        , (EnvironmentEntries (const ()), Just "infector: can't read the environment")
        , (RandomBytes 16 (const ()), Just "infector: can't get random bytes")
        , (ExecutablePath (const ()), Just "infector: can't find the path of the infector executable")
        , (MakeDirectories ["/work/a", "/work/b"] (), Just "infector: can't make the directories /work/a, /work/b")
        , (MakeNewDirectory "/work/run" (const ()), Just "infector: can't make the directory /work/run")
        , (RemoveRuns "/work/runs" [run] (), Just "infector: can't remove the earlier runs in /work/runs")
        , (WriteFileAtomically "/work/report.json" "{}" (const ()), Nothing)
        , (RunCabal ["test"] Map.empty "/work/layout" (const ()), Nothing)
        , (DirectoryEntries "/work/run/captures" (const ()), Just "infector: can't list /work/run/captures")
        , (RegularFilesBelow "/work/layout/dist-infector/build" (const ()), Just "infector: can't walk /work/layout/dist-infector/build")
        , (RunSuite (SuiteRun "/work/layout/layout-test" [] "/work/layout" Map.empty "/work/run/baseline/1") "/work/run/baseline/1.stdout" "/work/run/baseline/1.stderr" (const ()), Nothing)
        ]
