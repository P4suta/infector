{-# LANGUAGE OverloadedStrings #-}

-- | Each campaign failure's exit status and its rendering.
module CampaignFailureTests (campaignFailureTests) where

import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.CampaignFailure (
    CampaignFailure (
        AmbiguousPackageDescriptions,
        BaselineFailedIn,
        BuildFailedWithStatus,
        CabalDidNotStart,
        CaptureFailed,
        CaptureWithoutSuite,
        ConflictingMutantId,
        DisagreeingManifests,
        DuplicateCaptures,
        ForeignTracedName,
        MissingManifests,
        MissingPackageDescription,
        MixedPluginBuilds,
        ModuleInternalError,
        MutantWithoutStatus,
        PackageWithoutTestSuite,
        SuiteWithoutCapture,
        SuiteWithoutExecutable,
        UndecodableCapture,
        UnexpectedCaptureEntry,
        UnknownTracedMutant,
        UnreadablePackage,
        UnresolvableCapture
    ),
    campaignExitStatus,
    renderCampaignFailure,
 )
import Infector.Core.CaptureFile (CaptureFileFailure (MalformedCaptureJson))
import Infector.Core.EnvironmentChange (ResolutionFailure (StaleCapture))
import Infector.Core.ExitStatus (ExitStatus (BaselineFailed, BuildFailed, InfrastructureError))
import Infector.Core.MutableSources (DescriptionError (DescriptionError), PackageDescriptionFailure (UnreadablePackageDescription))
import Infector.Core.SuiteRun (ProcessEnding (ExitedWith, KilledBy))
import Infector.Protocol.MutantIdentity (MutantId, SourcePath, parseMutantId, parseSourcePath)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

campaignFailureTests :: TestTree
campaignFailureTests =
    testGroup
        "campaign failures"
        [ testCase "gives a failed build BuildFailed, a failed baseline BaselineFailed, and every other failure InfrastructureError" $ do
            failures <- examples
            [(failure, campaignExitStatus failure) | (failure, _) <- failures] @?= [(failure, expectedStatus failure) | (failure, _) <- failures]
        , testCase "renders each failure from infector: on, naming what failed and which file, suite, or mutant it concerns" $ do
            failures <- examples
            [(failure, renderCampaignFailure failure) | (failure, _) <- failures] @?= failures
        ]

{- | The exit status that each failure must have.
The match names every constructor, so a new failure without a row here stops the build.
-}
expectedStatus :: CampaignFailure -> ExitStatus
expectedStatus failure = case failure of
    MissingPackageDescription -> InfrastructureError
    AmbiguousPackageDescriptions _ -> InfrastructureError
    UnreadablePackage _ _ -> InfrastructureError
    PackageWithoutTestSuite _ -> InfrastructureError
    CaptureFailed _ -> InfrastructureError
    CabalDidNotStart -> InfrastructureError
    BuildFailedWithStatus _ -> BuildFailed
    UndecodableCapture _ _ -> InfrastructureError
    UnresolvableCapture _ _ -> InfrastructureError
    SuiteWithoutExecutable _ -> InfrastructureError
    SuiteWithoutCapture _ -> InfrastructureError
    CaptureWithoutSuite _ -> InfrastructureError
    DuplicateCaptures _ _ -> InfrastructureError
    MissingManifests _ _ -> InfrastructureError
    ModuleInternalError _ _ -> InfrastructureError
    MixedPluginBuilds _ -> InfrastructureError
    DisagreeingManifests _ _ -> InfrastructureError
    ConflictingMutantId _ -> InfrastructureError
    BaselineFailedIn{} -> BaselineFailed
    UnknownTracedMutant _ _ -> InfrastructureError
    ForeignTracedName{} -> InfrastructureError
    UnexpectedCaptureEntry _ -> InfrastructureError
    MutantWithoutStatus _ -> InfrastructureError

-- | One example of each failure, two of a failed baseline, with its rendering.
examples :: IO [(CampaignFailure, Text)]
examples = do
    layout <- sourcePath "src/Layout.hs"
    other <- sourcePath "src/Other.hs"
    mutant <- mutantId "0123456789abcdef"
    pure
        [ (MissingPackageDescription, "infector: the project root holds no .cabal file")
        , (AmbiguousPackageDescriptions ["a.cabal", "b.cabal"], "infector: the project root holds more than one .cabal file: a.cabal, b.cabal")
        , (UnreadablePackage "/work/layout/layout.cabal" (UnreadablePackageDescription (DescriptionError 3 5 "unexpected" :| [])), "infector: Cabal-syntax can't read /work/layout/layout.cabal at line 3, column 5")
        , (PackageWithoutTestSuite "/work/layout/layout.cabal", "infector: /work/layout/layout.cabal declares no test suite")
        , (CaptureFailed ["missing-salt", "value-not-unicode PATH"], "infector: a capture failed: missing-salt, value-not-unicode PATH")
        , (CabalDidNotStart, "infector: cabal didn't start")
        , (BuildFailedWithStatus 1, "infector: the build failed with status 1")
        , (UndecodableCapture "/work/run/captures/a.json" MalformedCaptureJson, "infector: the capture file /work/run/captures/a.json doesn't decode")
        , (UnresolvableCapture "/work/run/captures/a.json" StaleCapture, "infector: the capture file /work/run/captures/a.json doesn't fit the campaign's snapshot")
        , (SuiteWithoutExecutable "layout:test:layout-test", "infector: the build plan gives the suite layout:test:layout-test no executable")
        , (SuiteWithoutCapture "layout:test:layout-test", "infector: no capture names the executable of the suite layout:test:layout-test")
        , (CaptureWithoutSuite "/work/run/captures/a.json", "infector: the capture file /work/run/captures/a.json names no local test suite")
        , (DuplicateCaptures "/work/layout/layout-test" ["/work/run/captures/a.json", "/work/run/captures/b.json"], "infector: more than one capture names the executable /work/layout/layout-test: /work/run/captures/a.json, /work/run/captures/b.json")
        ,
            ( MissingManifests ((layout, ["/work/build/a.infector.json"]) :| [(other, [])]) ["/work/build/b.infector.json"]
            , Text.intercalate
                "\n"
                [ "infector: no current manifest exists for src/Layout.hs, src/Other.hs"
                , "infector: the manifest /work/build/a.infector.json is stale for src/Layout.hs"
                , "infector: the manifest /work/build/b.infector.json doesn't decode"
                ]
            )
        , (ModuleInternalError layout "panic", "infector: the plugin failed on src/Layout.hs: panic")
        , (MixedPluginBuilds ["/work/build/a.infector.json", "/work/build/b.infector.json"], "infector: the current manifests come from different builds of the plugin: /work/build/a.infector.json, /work/build/b.infector.json")
        , (DisagreeingManifests layout ["/work/build/a.infector.json", "/work/build/b.infector.json"], "infector: the current manifests of src/Layout.hs disagree: /work/build/a.infector.json, /work/build/b.infector.json")
        , (ConflictingMutantId mutant, "infector: two different mutants have the id 0123456789abcdef")
        , (BaselineFailedIn "layout:test:layout-test" (ExitedWith 1) "/work/run/baseline/1.stdout" "/work/run/baseline/1.stderr", "infector: the baseline of the suite layout:test:layout-test exited with status 1, and its output is in /work/run/baseline/1.stdout and /work/run/baseline/1.stderr")
        , (BaselineFailedIn "layout:test:layout-test" (KilledBy 9) "/work/run/baseline/1.stdout" "/work/run/baseline/1.stderr", "infector: the baseline of the suite layout:test:layout-test died of signal 9, and its output is in /work/run/baseline/1.stdout and /work/run/baseline/1.stderr")
        , (UnknownTracedMutant "layout:test:layout-test" "fedcba9876543210", "infector: the baseline of the suite layout:test:layout-test traced fedcba9876543210, which is no mutant of the campaign")
        , (ForeignTracedName mutant "layout:test:layout-test" "fedcba9876543210", "infector: the run of the mutant 0123456789abcdef in the suite layout:test:layout-test left fedcba9876543210 in its trace directory, where only the active mutant writes")
        , (UnexpectedCaptureEntry ".0123456789abcdef.json4242.tmp", "infector: the capture directory holds .0123456789abcdef.json4242.tmp, which is neither a capture nor a failure marker")
        , (MutantWithoutStatus mutant, "infector: the mutant phase gave the mutant 0123456789abcdef no status")
        ]

sourcePath :: Text -> IO SourcePath
sourcePath path = either (\rejection -> assertFailure ("expected a source path, but got " <> show rejection)) pure (parseSourcePath path)

mutantId :: Text -> IO MutantId
mutantId digits = either (\rejection -> assertFailure ("expected a mutant id, but got " <> show rejection)) pure (parseMutantId digits)
