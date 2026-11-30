{-# LANGUAGE OverloadedStrings #-}

{- | The reader of cabal's build plan on real plans, whose paths stand for this machine's paths.
The plan of the plain end-to-end fixture comes from cabal 3.16.1.0, and the other plan holds units of experiment 3.
-}
module BuildPlanTests (buildPlanTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Infector.Core.BuildPlan (
    BuildPlan (BuildPlan),
    BuildPlanDecodeFailure (BothUnitShapes, MalformedPlanJson, MissingPlanMember, NoUnitShape, UnknownComponentName, WrongPlanMemberType),
    ComponentName (ExecutableComponent, LibraryComponent, SetupComponent, TestSuiteComponent),
    PackageSource (LocalPackageSource, OtherPackageSource),
    PlanComponent (PlanComponent),
    PlanUnit (PlanUnit),
    UnitId (UnitId),
    decodeBuildPlan,
 )
import Infector.Core.ManifestFile (JsonType (ArrayType, ObjectType, StringType), MemberStep (ArrayElement, MemberKey))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import ToolFixtures (readToolFixture)

buildPlanTests :: TestTree
buildPlanTests =
    testGroup
        "build plan"
        [ readingTests
        , refusalTests
        ]

{- | Plans that the reader refuses, each with one fault in a small document.
A faulty unit sits after a valid one, so the path names its index.
-}
refusalTests :: TestTree
refusalTests =
    testGroup
        "refused"
        [ testCase "refuses bytes that aren't one JSON value" $
            case decodeBuildPlan "{\"compiler-id\": " of
                Left (MalformedPlanJson _) -> pure ()
                result -> assertFailure ("expected MalformedPlanJson with any message, but got " <> show result)
        , refuses "a top-level array" "[]" (WrongPlanMemberType [] ObjectType)
        , refuses "a plan without compiler-id" "{\"install-plan\": []}" (MissingPlanMember [MemberKey "compiler-id"])
        , refuses "a plan without install-plan" "{\"compiler-id\": \"ghc-9.14.1\"}" (MissingPlanMember [MemberKey "install-plan"])
        , refuses "a compiler-id that is a number" "{\"compiler-id\": 9, \"install-plan\": []}" (WrongPlanMemberType [MemberKey "compiler-id"] StringType)
        , refuses "an install-plan that is an object" "{\"compiler-id\": \"ghc-9.14.1\", \"install-plan\": {}}" (WrongPlanMemberType [MemberKey "install-plan"] ArrayType)
        , refuses "a unit that is a number" (planWith ["1"]) (WrongPlanMemberType (secondUnit []) ObjectType)
        , refuses "a unit without id" (planWith ["{\"pkg-name\": \"layout\", \"component-name\": \"lib\"}"]) (MissingPlanMember (secondUnit [MemberKey "id"]))
        , refuses "a unit without pkg-name" (planWith ["{\"id\": \"layout-0.1.0.0-inplace\", \"component-name\": \"lib\"}"]) (MissingPlanMember (secondUnit [MemberKey "pkg-name"]))
        , refuses "depends that are a string" (planWith [unitWith "\"component-name\": \"lib\", \"depends\": \"base\""]) (WrongPlanMemberType (secondUnit [MemberKey "depends"]) ArrayType)
        , refuses "a dist-dir that is a number" (planWith [unitWith "\"component-name\": \"lib\", \"dist-dir\": 1"]) (WrongPlanMemberType (secondUnit [MemberKey "dist-dir"]) StringType)
        , refuses "a local source without path" (planWith [unitWith "\"component-name\": \"lib\", \"pkg-src\": {\"type\": \"local\"}"]) (MissingPlanMember (secondUnit [MemberKey "pkg-src", MemberKey "path"]))
        , refuses "an unknown component name" (planWith [unitWith "\"component-name\": \"library\""]) (UnknownComponentName (secondUnit [MemberKey "component-name"]) "library")
        , refuses "a component name without the name after its kind" (planWith [unitWith "\"component-name\": \"lib:\""]) (UnknownComponentName (secondUnit [MemberKey "component-name"]) "lib:")
        , refuses
            "an unknown component name in a components object"
            (planWith [unitWith "\"components\": {\"lib\": {}, \"foo:bar\": {}}"])
            (UnknownComponentName (secondUnit [MemberKey "components", MemberKey "foo:bar"]) "foo:bar")
        , refuses "a unit with both shapes of components" (planWith [unitWith "\"component-name\": \"lib\", \"components\": {\"lib\": {}}"]) (BothUnitShapes (secondUnit []))
        , refuses "a configured unit with neither shape of components" (planWith [unitWith "\"type\": \"configured\""]) (NoUnitShape (secondUnit []))
        , refuses "a unit without type and with neither shape of components" (planWith [unitWith "\"style\": \"local\""]) (NoUnitShape (secondUnit []))
        ]
  where
    refuses :: String -> ByteString -> BuildPlanDecodeFailure -> TestTree
    refuses description bytes failure = testCase ("refuses " <> description) (decodeBuildPlan bytes @?= Left failure)

-- | The path to a member of the second unit of the install plan.
secondUnit :: [MemberStep] -> [MemberStep]
secondUnit steps = [MemberKey "install-plan", ArrayElement 1] <> steps

-- | A plan of the compiler @ghc-9.14.1@ whose install plan holds the unit of the library @layout@, then these units.
planWith :: [ByteString] -> ByteString
planWith units = "{\"compiler-id\": \"ghc-9.14.1\", \"install-plan\": [" <> ByteString.intercalate ", " (layoutLibrary : units) <> "]}"
  where
    layoutLibrary :: ByteString
    layoutLibrary = unitWith "\"type\": \"configured\", \"style\": \"local\", \"component-name\": \"lib\""

-- | A unit with an id and a package name, and these members.
unitWith :: ByteString -> ByteString
unitWith members = "{\"id\": \"layout-0.1.0.0-inplace\", \"pkg-name\": \"layout\", " <> members <> "}"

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
