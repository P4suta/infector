{-# LANGUAGE OverloadedStrings #-}

-- | The decisions of a campaign about the project's shape and the build's outcome.
module CampaignTests (campaignTests) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.Core.Campaign (buildOutcome, packageDescriptionFile, packageShape)
import Infector.Core.CampaignFailure (
    CampaignFailure (AmbiguousPackageDescriptions, BuildFailedWithStatus, CabalDidNotStart, CabalKilledBy, CaptureFailed, MissingPackageDescription, PackageWithoutTestSuite, UnreadablePackage),
 )
import Infector.Core.MutableSources (ComponentSources, componentSources, testSuiteNames)
import Infector.Core.ProcessEnding (ProcessEnding (ExitedWith, KilledBy))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

campaignTests :: TestTree
campaignTests =
    testGroup
        "campaign"
        [ testGroup
            "project shape"
            [ testCase "takes the one regular file whose name ends in .cabal" $
                packageDescriptionFile ["README.md", "layout.cabal", "cabal.project", "layout.cabal.orig"] @?= Right "layout.cabal"
            , testCase "refuses a root without a .cabal file" $
                packageDescriptionFile ["README.md", "cabal.project", "layout.cabal.orig"] @?= Left MissingPackageDescription
            , testCase "refuses a root with several .cabal files, naming them in ascending order" $
                packageDescriptionFile ["b.cabal", "README.md", "a.cabal"] @?= Left (AmbiguousPackageDescriptions ["a.cabal", "b.cabal"])
            , testCase "ignores a name that starts with a dot, as cabal does, a file named exactly .cabal included" $
                [packageDescriptionFile names | names <- [[".cabal"], [".layout.cabal"], [".cabal", "layout.cabal"], ["layout.cabal", ".layout.cabal"]]]
                    @?= [Left MissingPackageDescription, Left MissingPackageDescription, Right "layout.cabal", Right "layout.cabal"]
            , testCase "names the test suites of a description in its order" $
                testSuiteNames withSuites @?= Right ["layout-test", "doctests"]
            , testCase "names no test suite of a description with a library, an executable, and a benchmark alone" $
                testSuiteNames withoutSuites @?= Right []
            , testCase "gives the test suites of a package that declares them" $
                fst <$> packageShape descriptionPath withSuites @?= Right ("layout-test" :| ["doctests"])
            , testCase "gives the components that componentSources gives, for each package with a test suite" $ do
                let packages :: [ByteString]
                    packages = [withSuites, withSourceDirectories]
                    components :: [Either CampaignFailure [ComponentSources]]
                    components = map (either (Left . UnreadablePackage descriptionPath) Right . componentSources) packages
                map (either (const 0) length) components @?= [1, 2 :: Int]
                map (fmap snd . packageShape descriptionPath) packages @?= components
            , testCase "refuses a package without a test suite before cabal starts" $
                packageShape descriptionPath withoutSuites @?= Left (PackageWithoutTestSuite descriptionPath)
            , testCase "refuses a description that Cabal-syntax can't read, naming its path and Cabal-syntax's failure" $
                case (testSuiteNames unreadable, componentSources unreadable) of
                    (Left _, Left failure) -> packageShape descriptionPath unreadable @?= Left (UnreadablePackage descriptionPath failure)
                    results -> assertFailure ("expected Cabal-syntax to refuse the description, but got " <> show results)
            ]
        , testGroup
            "build outcome"
            [ testCase "goes on after cabal exited with status 0 and no marker" $
                buildOutcome (Just (ExitedWith 0)) [] @?= Right ()
            , testCase "fails with the markers' lines beside cabal's status 0" $
                buildOutcome (Just (ExitedWith 0)) ["missing-salt"] @?= Left (CaptureFailed ["missing-salt"])
            , testCase "fails with the markers' lines in ascending order beside another status, a repeated line included" $
                buildOutcome (Just (ExitedWith 1)) ["value-not-unicode PATH", "missing-salt", "missing-salt"] @?= Left (CaptureFailed ["missing-salt", "missing-salt", "value-not-unicode PATH"])
            , testCase "fails with the markers' lines also beside cabal that didn't start" $
                buildOutcome Nothing ["missing-salt"] @?= Left (CaptureFailed ["missing-salt"])
            , testCase "fails for cabal that didn't start" $
                buildOutcome Nothing [] @?= Left CabalDidNotStart
            , testCase "fails as a failed build with cabal's status other than 0" $
                [buildOutcome (Just (ExitedWith status)) [] | status <- [1, 130]] @?= [Left (BuildFailedWithStatus 1), Left (BuildFailedWithStatus 130)]
            , testCase "fails as cabal killed by a signal, an infrastructure error, unless a marker wins" $
                [buildOutcome (Just (KilledBy 9)) markers | markers <- [[], ["missing-salt"]]] @?= [Left (CabalKilledBy 9), Left (CaptureFailed ["missing-salt"])]
            ]
        ]

-- | A package with a library, two test suites, and a benchmark between them.
withSuites :: ByteString
withSuites =
    description
        [ "library"
        , "  exposed-modules: Layout"
        , "  build-depends: base"
        , ""
        , "test-suite layout-test"
        , "  type: exitcode-stdio-1.0"
        , "  main-is: Main.hs"
        , "  build-depends: base"
        , ""
        , "benchmark layout-bench"
        , "  type: exitcode-stdio-1.0"
        , "  main-is: Bench.hs"
        , "  build-depends: base"
        , ""
        , "test-suite doctests"
        , "  type: exitcode-stdio-1.0"
        , "  main-is: Doctests.hs"
        , "  build-depends: base"
        ]

-- | A package with a library, an executable, and a benchmark, and no test suite.
withoutSuites :: ByteString
withoutSuites =
    description
        [ "library"
        , "  exposed-modules: Layout"
        , "  build-depends: base"
        , ""
        , "executable layout"
        , "  main-is: Main.hs"
        , "  build-depends: base"
        , ""
        , "benchmark layout-bench"
        , "  type: exitcode-stdio-1.0"
        , "  main-is: Bench.hs"
        , "  build-depends: base"
        ]

-- | A package whose library, executable, and test suite each name a source directory.
withSourceDirectories :: ByteString
withSourceDirectories =
    description
        [ "library"
        , "  exposed-modules: Layout"
        , "  other-modules: Layout.Internal"
        , "  hs-source-dirs: src"
        , "  build-depends: base"
        , ""
        , "executable layout"
        , "  main-is: Main.hs"
        , "  hs-source-dirs: app"
        , "  build-depends: base"
        , ""
        , "test-suite layout-test"
        , "  type: exitcode-stdio-1.0"
        , "  main-is: Main.hs"
        , "  hs-source-dirs: test"
        , "  build-depends: base"
        ]

-- | The path of the package description in each case.
descriptionPath :: FilePath
descriptionPath = "/work/layout/layout.cabal"

-- | Bytes whose stanza header Cabal-syntax can't read.
unreadable :: ByteString
unreadable = description ["test-suite"]

-- | A package description with these lines after its header.
description :: [Text] -> ByteString
description stanzas = encodeUtf8 (Text.unlines (["cabal-version: 3.0", "name: layout", "version: 0.1.0.0", ""] <> stanzas))
