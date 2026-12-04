{-# LANGUAGE OverloadedStrings #-}

{- | The reader of cabal's build plan on real plans, whose paths stand for this machine's paths.
The plan of the plain end-to-end fixture comes from cabal 3.16.1.0, and the other plan holds units of experiment 3.
-}
module BuildPlanTests (buildPlanTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Infector.Core.BuildPlan (
    BuildPlan (BuildPlan),
    BuildPlanDecodeFailure (BothUnitShapes, MalformedPlanJson, MissingPlanMember, NoUnitShape, UnknownComponentName, WrongPlanMemberType),
    ComponentName (
        BenchmarkComponent,
        ExecutableComponent,
        ForeignLibraryComponent,
        LibraryComponent,
        SetupComponent,
        SubLibraryComponent,
        TestSuiteComponent
    ),
    JsonType (ArrayType, BooleanType, ObjectType, StringType),
    LocalTestSuite (LocalTestSuite),
    LocalUnit (LocalUnit),
    MemberStep (ArrayElement, MemberKey),
    PackageSource (LocalPackageSource, OtherPackageSource),
    PlanComponent (PlanComponent),
    PlanUnit (PlanUnit, unitFlags, unitId, unitSource, unitStyle, unitType),
    UnitId (UnitId),
    decodeBuildPlan,
    localTestSuites,
    localUnits,
    owningUnit,
    testBuildUnits,
 )

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import ToolFixtures (readToolFixture)

buildPlanTests :: TestTree
buildPlanTests =
    testGroup
        "build plan"
        [ readingTests
        , refusalTests
        , leniencyTests
        , queryTests
        ]

{- | The queries on plans built in the tests, so they don't depend on the reader.
In the plain plan, the library's @dist-dir@ is a prefix of its suite's @dist-dir@.
The owner of a file is the unit with the longest prefix.
-}
queryTests :: TestTree
queryTests =
    testGroup
        "queries"
        [ testCase "gives the test suite of the plain plan with its suite id, executable, and dist-dir" $
            localTestSuites layoutPlan
                @?= [LocalTestSuite "layout:test:layout-test" (Just (layoutSuiteDistDir <> "/build/layout-test/layout-test")) (Just layoutSuiteDistDir)]
        , testCase "gives the test suites of local units in either shape, with the dist-dir of a whole-package unit" $
            localTestSuites customAndStorePlan
                @?= [ LocalTestSuite "alpha:test:alpha-test" (Just (projectBuild <> "/alpha-0.1.0.0/t/alpha-test/build/alpha-test/alpha-test")) (Just (projectBuild <> "/alpha-0.1.0.0/t/alpha-test"))
                    , LocalTestSuite "gamma:test:gamma-test" (Just (projectBuild <> "/gamma-0.1.0.0/build/gamma-test/gamma-test")) (Just (projectBuild <> "/gamma-0.1.0.0"))
                    ]
        , testCase "gives no test suite of a unit from the store" $
            localTestSuites (BuildPlan "ghc-9.14.1" Nothing [fromStore "tasty-1.5.5-0a1b2c3d" "tasty" [PlanComponent (TestSuiteComponent "tasty-test") (Just "/store/tasty-test") [] []]])
                @?= []
        , testCase "keeps local libraries, transitive build tools, and test units across package boundaries" $ do
            let unit name kind depends tools = local name name "/src" "/build" [PlanComponent kind Nothing (map UnitId depends) (map UnitId tools)]
                units =
                    [ unit "model" LibraryComponent ["base"] ["codegen"]
                    , unit "unbuilt" LibraryComponent [] []
                    , unit "codegen" (ExecutableComponent "gen") [] []
                    , unit "spec" (TestSuiteComponent "suite") ["model"] []
                    , preExisting "base" "base"
                    ]
            map unitId (testBuildUnits (BuildPlan "ghc-9.14.1" Nothing units)) @?= map UnitId ["model", "codegen", "spec"]
        , testCase "gives the local units of the plain plan with their source paths" $
            localUnits layoutPlan
                @?= [ LocalUnit (UnitId "layout-0.1.0.0-inplace") "layout" "/work/layout"
                    , LocalUnit (UnitId "layout-0.1.0.0-inplace-layout-test") "layout" "/work/layout"
                    ]
        , testCase "gives the local units of a plan with units from the store and pre-existing units, and none of those" $
            localUnits customAndStorePlan
                @?= [ LocalUnit (UnitId "alpha-0.1.0.0-inplace") "alpha" "/work/project/alpha"
                    , LocalUnit (UnitId "alpha-0.1.0.0-inplace-alpha-test") "alpha" "/work/project/alpha"
                    , LocalUnit (UnitId "gamma-0.1.0.0-inplace") "gamma" "/work/project/gamma"
                    ]
        , testCase "gives no local unit whose source isn't a local directory" $
            localUnits (BuildPlan "ghc-9.14.1" Nothing [(local "layout-0.1.0.0-inplace" "layout" "/work/layout" "/work/layout/dist" []){unitSource = Just (OtherPackageSource "local-tarball")}])
                @?= []
        , owns "a file below the suite's dist-dir to the suite, although the library's dist-dir is a prefix too" layoutPlan (layoutSuiteDistDir <> "/build/Main.hi.infector.json") (Just "layout-0.1.0.0-inplace-layout-test")
        , owns "a file below only the library's dist-dir to the library" layoutPlan (layoutDistDir <> "/build/Layout.hi.infector.json") (Just "layout-0.1.0.0-inplace")
        , owns "no file in a sibling directory whose name starts with the dist-dir's name" layoutPlan (layoutDistDir <> "-extra/build/Layout.hi.infector.json") Nothing
        , owns "no file outside every dist-dir" layoutPlan "/work/other/build/Other.hi.infector.json" Nothing
        , owns "the executable of a whole-package unit's suite to that unit" customAndStorePlan (projectBuild <> "/gamma-0.1.0.0/build/gamma-test/gamma-test") (Just "gamma-0.1.0.0-inplace")
        , owns "no file of the store, whose units have no dist-dir" customAndStorePlan "/store/ghc-9.14.1-bcbf/hsc2hs-0.68.10-30b82121/bin/hsc2hs" Nothing
        , owns
            "a file to a unit whose dist-dir ends with a slash"
            (BuildPlan "ghc-9.14.1" Nothing [local "layout-0.1.0.0-inplace" "layout" "/work/layout" "/work/layout/dist/" []])
            "/work/layout/dist/build/Layout.hi.infector.json"
            (Just "layout-0.1.0.0-inplace")
        , owns
            "no file to a unit that isn't local, although its dist-dir is a prefix"
            (BuildPlan "ghc-9.14.1" Nothing [(local "layout-0.1.0.0-inplace" "layout" "/work/layout" "/work/layout/dist" []){unitStyle = Just "global"}])
            "/work/layout/dist/build/Layout.hi.infector.json"
            Nothing
        , owns "no relative file whose components agree with the library's absolute dist-dir" layoutPlan (drop 1 layoutDistDir <> "/build/Layout.hi.infector.json") Nothing
        , owns "no relative file below an absolute dist-dir whose components agree" (distDirs [("absolute", "/a/b")]) "a/b/M.hi.infector.json" Nothing
        , owns "no absolute file below a relative dist-dir whose components agree" (distDirs [("relative", "a/b")]) "/a/b/M.hi.infector.json" Nothing
        , owns "no relative file to the dist-dir /" (distDirs [("root", "/")]) "a/M.hi.infector.json" Nothing
        , owns
            "a relative file to a relative dist-dir, although a longer absolute dist-dir has agreeing components"
            (distDirs [("absolute", "/a/b/c"), ("relative", "a/b")])
            "a/b/c/M.hi.infector.json"
            (Just "relative")
        , owns "an absolute file to the dist-dir /" (distDirs [("root", "/")]) "/a/M.hi.infector.json" (Just "root")
        , owns "a relative file to the empty dist-dir" (distDirs [("empty", "")]) "a/M.hi.infector.json" (Just "empty")
        , owns "no absolute file to the empty dist-dir" (distDirs [("empty", "")]) "/a/M.hi.infector.json" Nothing
        , owns "a relative file to a relative dist-dir whose components it starts with" (distDirs [("relative", "a/b")]) "a/b/M.hi.infector.json" (Just "relative")
        , owns "a file whose path doubles a slash to the dist-dir with the same components" (distDirs [("layout", "/work/layout/dist")]) "/work/layout//dist/build/M.hi.infector.json" (Just "layout")
        , owns
            "a file to the first of two units whose dist-dirs have the same components"
            (distDirs [("first", "/work/layout/dist"), ("second", "/work/layout/dist/")])
            "/work/layout/dist/build/M.hi.infector.json"
            (Just "first")
        ]
  where
    owns :: String -> BuildPlan -> FilePath -> Maybe Text -> TestTree
    owns description plan path owner = testCase ("owns " <> description) (owningUnit plan path @?= fmap UnitId owner)

    -- A plan of local units with these identifiers and dist-dirs, in this order.
    distDirs :: [(Text, FilePath)] -> BuildPlan
    distDirs units = BuildPlan "ghc-9.14.1" Nothing [local identifier "layout" "/work/layout" distDir [] | (identifier, distDir) <- units]

    layoutDistDir :: FilePath
    layoutDistDir = "/work/layout/dist-newstyle/build/aarch64-osx/ghc-9.14.1/layout-0.1.0.0"

    layoutSuiteDistDir :: FilePath
    layoutSuiteDistDir = layoutDistDir <> "/t/layout-test"

    projectBuild :: FilePath
    projectBuild = "/work/project/dist-newstyle/build/aarch64-osx/ghc-9.14.1"

-- | Plans that the reader accepts although they lack members or hold members that it doesn't use.
leniencyTests :: TestTree
leniencyTests =
    testGroup
        "lenient"
        [ accepts
            "ignores members that it doesn't use"
            (planWith [unitWith "\"component-name\": \"lib\", \"build-info\": \"build-info.json\", \"flags\": {\"debug\": true}, \"pkg-version\": \"0.1.0.0\""])
            ((bareUnit [PlanComponent LibraryComponent Nothing [] []]){unitFlags = Map.singleton "debug" True})
        , accepts
            "reads absent dependency lists as empty and an absent bin-file as none"
            (planWith [unitWith "\"component-name\": \"exe:layout-tool\""])
            (bareUnit [PlanComponent (ExecutableComponent "layout-tool") Nothing [] []])
        , accepts
            "reads a source from a repository, which has no path, as its type"
            (planWith [unitWith "\"component-name\": \"lib\", \"pkg-src\": {\"type\": \"repo-tar\", \"repo\": {\"type\": \"secure-repo\"}}"])
            ((bareUnit [PlanComponent LibraryComponent Nothing [] []]){unitSource = Just (OtherPackageSource "repo-tar")})
        , accepts
            "drops only a final /. from a local source's path"
            (planWith [unitWith "\"component-name\": \"lib\", \"pkg-src\": {\"type\": \"local\", \"path\": \"/work/./layout/.\"}"])
            ((bareUnit [PlanComponent LibraryComponent Nothing [] []]){unitSource = Just (LocalPackageSource "/work/./layout")})
        , accepts
            "keeps a final / of a local source's path"
            (planWith [unitWith "\"component-name\": \"lib\", \"pkg-src\": {\"type\": \"local\", \"path\": \"/work/layout/\"}"])
            ((bareUnit [PlanComponent LibraryComponent Nothing [] []]){unitSource = Just (LocalPackageSource "/work/layout/")})
        , accepts
            "reads every kind of component name in a components object, in the order of the names"
            (planWith [unitWith "\"components\": {\"test:t\": {}, \"setup\": {}, \"lib\": {}, \"lib:helpers\": {}, \"flib:f\": {}, \"exe:e\": {}, \"bench:b\": {}}"])
            ( bareUnit
                [ PlanComponent (BenchmarkComponent "b") Nothing [] []
                , PlanComponent (ExecutableComponent "e") Nothing [] []
                , PlanComponent (ForeignLibraryComponent "f") Nothing [] []
                , PlanComponent LibraryComponent Nothing [] []
                , PlanComponent (SubLibraryComponent "helpers") Nothing [] []
                , PlanComponent SetupComponent Nothing [] []
                , PlanComponent (TestSuiteComponent "t") Nothing [] []
                ]
            )
        , accepts
            "reads a pre-existing unit with neither shape of components and its depends as a unit without components"
            (planWith [unitWith "\"type\": \"pre-existing\", \"depends\": [\"rts-1.0.3\"]"])
            ((bareUnit []){unitType = Just "pre-existing"})
        ]
  where
    accepts :: String -> ByteString -> PlanUnit -> TestTree
    accepts description bytes unit = testCase description (decodeBuildPlan bytes @?= Right (BuildPlan "ghc-9.14.1" Nothing [layoutLibraryUnit, unit]))

-- | The unit of the library @layout@ that every small plan starts with.
layoutLibraryUnit :: PlanUnit
layoutLibraryUnit = (bareUnit [PlanComponent LibraryComponent Nothing [] []]){unitType = Just "configured", unitStyle = Just "local"}

-- | A unit of @layout@ with only an id, a package name, and these components.
bareUnit :: [PlanComponent] -> PlanUnit
bareUnit = PlanUnit (UnitId "layout-0.1.0.0-inplace") "layout" Nothing Nothing Nothing Nothing Map.empty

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
        , refuses "a package flag with a string value" (planWith [unitWith "\"component-name\": \"lib\", \"flags\": {\"debug\": \"false\"}"]) (WrongPlanMemberType (secondUnit [MemberKey "flags", MemberKey "debug"]) BooleanType)
        , refuses "a dist-dir that is a number" (planWith [unitWith "\"component-name\": \"lib\", \"dist-dir\": 1"]) (WrongPlanMemberType (secondUnit [MemberKey "dist-dir"]) StringType)
        , refuses "a dist-dir that holds null, although dist-dir may be absent" (planWith [unitWith "\"component-name\": \"lib\", \"dist-dir\": null"]) (WrongPlanMemberType (secondUnit [MemberKey "dist-dir"]) StringType)
        , refuses "depends that hold null, although absent depends read as empty" (planWith [unitWith "\"component-name\": \"lib\", \"depends\": null"]) (WrongPlanMemberType (secondUnit [MemberKey "depends"]) ArrayType)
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
        (Just "aarch64-osx")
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
        (Just "aarch64-osx")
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
        , ( fromStore
                "hsc2hs-0.68.10-30b82121"
                "hsc2hs"
                [ PlanComponent
                    (ExecutableComponent "hsc2hs")
                    (Just "/store/ghc-9.14.1-bcbf/hsc2hs-0.68.10-30b82121/bin/hsc2hs")
                    (map UnitId ["base-4.22.0.0-1f90", "containers-0.8-034d", "directory-1.3.10.0-8cf8", "filepath-1.5.4.0-a60d", "process-1.6.26.1-0fc1"])
                    []
                ]
          )
            { unitFlags = Map.singleton "in-ghc-tree" False
            }
        , preExisting "rts-1.0.3" "rts"
        ]
  where
    buildDirectory :: FilePath
    buildDirectory = "/work/project/dist-newstyle/build/aarch64-osx/ghc-9.14.1"

    base :: UnitId
    base = UnitId "base-4.22.0.0-1f90"

-- | A unit of the global package database, which carries neither shape of components.
preExisting :: Text -> Text -> PlanUnit
preExisting identifier name = PlanUnit (UnitId identifier) name (Just "pre-existing") Nothing Nothing Nothing Map.empty []

-- | A configured unit of the project.
local :: Text -> Text -> FilePath -> FilePath -> [PlanComponent] -> PlanUnit
local identifier name source distDir = PlanUnit (UnitId identifier) name (Just "configured") (Just "local") (Just (LocalPackageSource source)) (Just distDir) Map.empty

-- | A configured unit from the store, from Hackage's repository, without a @dist-dir@.
fromStore :: Text -> Text -> [PlanComponent] -> PlanUnit
fromStore identifier name = PlanUnit (UnitId identifier) name (Just "configured") (Just "global") (Just (OtherPackageSource "repo-tar")) Nothing Map.empty
