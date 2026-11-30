{-# LANGUAGE OverloadedStrings #-}

{- | The reader of cabal's build plan on real plans, whose paths stand for this machine's paths.
The plan of the plain end-to-end fixture comes from cabal 3.16.1.0, and the other plan holds units of experiment 3.
-}
module BuildPlanTests (buildPlanTests) where

import Data.Text (Text)
import Infector.Core.BuildPlan (
    BuildPlan (BuildPlan),
    ComponentName (ExecutableComponent, LibraryComponent, SetupComponent, TestSuiteComponent),
    PackageSource (LocalPackageSource, OtherPackageSource),
    PlanComponent (PlanComponent),
    PlanUnit (PlanUnit),
    UnitId (UnitId),
    decodeBuildPlan,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import ToolFixtures (readToolFixture)

buildPlanTests :: TestTree
buildPlanTests =
    testGroup
        "build plan"
        [ readingTests
        ]

readingTests :: TestTree
readingTests =
    testGroup
        "reading"
        [ testCase "reads the plan of the plain fixture with its pre-existing units, its library, and its test suite" $ do
            bytes <- readToolFixture "build-plans/layout.json"
            decodeBuildPlan bytes @?= Right layoutPlan
        , testCase "reads a plan with a whole-package unit, units from the store, and pre-existing units" $ do
            bytes <- readToolFixture "build-plans/custom-and-store.json"
            decodeBuildPlan bytes @?= Right customAndStorePlan
        ]

-- | The plan of the plain fixture, with the library's source path without its final @/.@.
layoutPlan :: BuildPlan
layoutPlan =
    BuildPlan
        "ghc-9.14.1"
        [ preExisting "base-4.22.0.0-1f90" "base"
        , preExisting "ghc-internal-9.1401.0-0c3b" "ghc-internal"
        , preExisting "ghc-prim-0.13.1-36ee" "ghc-prim"
        , local
            "layout-0.1.0.0-inplace"
            "layout"
            "/work/layout"
            layoutDistDir
            [PlanComponent LibraryComponent Nothing [UnitId "base-4.22.0.0-1f90"] []]
        , local
            "layout-0.1.0.0-inplace-layout-test"
            "layout"
            "/work/layout"
            (layoutDistDir <> "/t/layout-test")
            [ PlanComponent
                (TestSuiteComponent "layout-test")
                (Just (layoutDistDir <> "/t/layout-test/build/layout-test/layout-test"))
                [UnitId "base-4.22.0.0-1f90", UnitId "layout-0.1.0.0-inplace"]
                []
            ]
        , preExisting "rts-1.0.3" "rts"
        ]
  where
    layoutDistDir :: FilePath
    layoutDistDir = "/work/layout/dist-newstyle/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0"

{- | The plan of experiment 3's units, whose Custom package @gamma@ carries its components in one object, in the order of their names.
Units from the store have the style @global@, a source from a repository, and no @dist-dir@.
-}
customAndStorePlan :: BuildPlan
customAndStorePlan =
    BuildPlan
        "ghc-9.14.1"
        [ local
            "alpha-0.1.0.0-inplace"
            "alpha"
            "/work/project/alpha"
            (buildDirectory <> "/alpha-0.1.0.0")
            [PlanComponent LibraryComponent Nothing [base] []]
        , local
            "alpha-0.1.0.0-inplace-alpha-test"
            "alpha"
            "/work/project/alpha"
            (buildDirectory <> "/alpha-0.1.0.0/t/alpha-test")
            [ PlanComponent
                (TestSuiteComponent "alpha-test")
                (Just (buildDirectory <> "/alpha-0.1.0.0/t/alpha-test/build/alpha-test/alpha-test"))
                [UnitId "alpha-0.1.0.0-inplace", base]
                []
            ]
        , preExisting "base-4.22.0.0-1f90" "base"
        , fromStore "clr-2.3.7-f6d7ada9" "colour" [PlanComponent LibraryComponent Nothing [base] []]
        , local
            "gamma-0.1.0.0-inplace"
            "gamma"
            "/work/project/gamma"
            (buildDirectory <> "/gamma-0.1.0.0")
            [ PlanComponent LibraryComponent Nothing [base] []
            , PlanComponent SetupComponent Nothing [UnitId "Cabal-3.16.0.0-4c16", base] []
            , PlanComponent (TestSuiteComponent "gamma-test") (Just (buildDirectory <> "/gamma-0.1.0.0/build/gamma-test/gamma-test")) [base] []
            ]
        , fromStore
            "hsc2hs-0.68.10-30b82121"
            "hsc2hs"
            [ PlanComponent
                (ExecutableComponent "hsc2hs")
                (Just "/store/ghc-9.14.1-bcbf/hsc2hs-0.68.10-30b82121/bin/hsc2hs")
                (map UnitId ["base-4.22.0.0-1f90", "containers-0.8-034d", "directory-1.3.10.0-8cf8", "filepath-1.5.4.0-a60d", "process-1.6.26.1-0fc1"])
                []
            ]
        , preExisting "rts-1.0.3" "rts"
        ]
  where
    buildDirectory :: FilePath
    buildDirectory = "/work/project/dist-newstyle/build/aarch64-osx/ghc-9.14.1"

    base :: UnitId
    base = UnitId "base-4.22.0.0-1f90"

-- | A unit of the global package database, which carries neither shape of components.
preExisting :: Text -> Text -> PlanUnit
preExisting identifier name = PlanUnit (UnitId identifier) name (Just "pre-existing") Nothing Nothing Nothing []

-- | A configured unit of the project.
local :: Text -> Text -> FilePath -> FilePath -> [PlanComponent] -> PlanUnit
local identifier name source distDir = PlanUnit (UnitId identifier) name (Just "configured") (Just "local") (Just (LocalPackageSource source)) (Just distDir)

-- | A configured unit from the store, from Hackage's repository, without a @dist-dir@.
fromStore :: Text -> Text -> [PlanComponent] -> PlanUnit
fromStore identifier name = PlanUnit (UnitId identifier) name (Just "configured") (Just "global") (Just (OtherPackageSource "repo-tar")) Nothing
