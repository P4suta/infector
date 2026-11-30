{-# LANGUAGE OverloadedStrings #-}

{- | The two steps that find mutable source files: reading a package description, and deciding over the paths that exist.
The decision runs on the sources that the tests build, so it doesn't depend on the reader.
-}
module MutableSourcesTests (mutableSourcesTests) where

import Data.Foldable (toList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Core.MutableSources (
    ComponentSources (ComponentSources),
    DescriptionError (descriptionErrorColumn, descriptionErrorLine),
    PackageDescriptionFailure (UnreadablePackageDescription),
    SourceComponent (Executable, ForeignLibrary, PublicLibrary, SubLibrary),
    componentSources,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import ToolFixtures (readToolFixture)

mutableSourcesTests :: TestTree
mutableSourcesTests =
    testGroup
        "mutable sources"
        [ readingTests
        ]

-- | The sources of each component that a package description gives, read from small descriptions.
readingTests :: TestTree
readingTests =
    testGroup
        "componentSources"
        [ readsAs "the plain fixture's library and nothing of its test suite" "e2e/plain/layout.cabal" layoutSources
        , readsAs
            "a library, a sub-library, a foreign library, and two executables, and nothing of the test suite and the benchmark"
            "package-descriptions/component-kinds/kinds.cabal"
            kindsSources
        , readsAs
            "the modules and source directories of both branches of a conditional, in the order of the tree"
            "package-descriptions/conditionals/conditional.cabal"
            conditionalSources
        , readsAs
            "the modules and source directories of a common stanza before the stanza's own"
            "package-descriptions/common-stanza/common.cabal"
            commonSources
        , readsAs
            "source directories in the order of the description, which isn't the order of their names"
            "package-descriptions/several-directories/several.cabal"
            severalSources
        , readsAs
            "the modules of autogen-modules apart from the other modules"
            "package-descriptions/autogen-modules/generated.cabal"
            generatedSources
        , readsAs
            "a signature apart from the modules"
            "package-descriptions/signature/signature.cabal"
            signatureSources
        , readsAs
            "the modules of a library, whatever files a source directory holds"
            "package-descriptions/preprocessed/preprocessed.cabal"
            preprocessedSources
        , readsAs
            "only the library of a package whose test suite and benchmark list a module of the same name"
            "package-descriptions/shared-module-name/shared.cabal"
            sharedSources
        , testCase "refuses a description that Cabal-syntax can't read, with the line and the column of its error" $ do
            bytes <- readToolFixture "package-descriptions/unparsable/broken.cabal"
            case componentSources bytes of
                Left (UnreadablePackageDescription errors) -> [(descriptionErrorLine failure, descriptionErrorColumn failure) | failure <- toList errors] @?= [(8, 25)]
                result -> assertFailure ("expected the errors of Cabal-syntax, but got " <> show result)
        ]
  where
    readsAs :: String -> FilePath -> [ComponentSources] -> TestTree
    readsAs description fixture expected =
        testCase ("reads " <> description) $ do
            bytes <- readToolFixture fixture
            componentSources bytes @?= Right expected

layoutSources :: [ComponentSources]
layoutSources = [library ["src"] ["Layout"]]

kindsSources :: [ComponentSources]
kindsSources =
    [ library ["src"] ["Kinds", "Kinds.Internal"]
    , ComponentSources (SubLibrary "helpers") ["helpers"] Nothing (modules ["Helpers"]) Set.empty Set.empty
    , ComponentSources (ForeignLibrary "kinds-shim") ["shim"] Nothing (modules ["Shim"]) Set.empty Set.empty
    , ComponentSources (Executable "kinds") ["app"] (Just "Main.hs") (modules ["App.Options"]) Set.empty Set.empty
    , ComponentSources (Executable "kinds-tool") ["."] (Just "tool/Tool.hs") Set.empty Set.empty Set.empty
    ]

conditionalSources :: [ComponentSources]
conditionalSources = [library ["src", "src-windows", "src-posix"] ["Conditional", "Platform.Posix", "Platform.Windows"]]

commonSources :: [ComponentSources]
commonSources = [library ["shared", "src"] ["Common", "Shared.Util"]]

severalSources :: [ComponentSources]
severalSources = [library ["second", "first"] ["Both", "Once", "Twice"]]

generatedSources :: [ComponentSources]
generatedSources = [ComponentSources PublicLibrary ["src"] Nothing (modules ["Generated"]) (modules ["PackageInfo_generated", "Paths_generated"]) Set.empty]

signatureSources :: [ComponentSources]
signatureSources = [ComponentSources PublicLibrary ["src"] Nothing (modules ["Uses"]) Set.empty (modules ["Str"])]

preprocessedSources :: [ComponentSources]
preprocessedSources = [library ["src"] ["Bindings", "Lexer", "Missing"]]

sharedSources :: [ComponentSources]
sharedSources = [library ["src"] ["Foo"]]

-- | The public library with these source directories and modules, and without autogenerated modules and signatures.
library :: [FilePath] -> [Text] -> ComponentSources
library directories names = ComponentSources PublicLibrary directories Nothing (modules names) Set.empty Set.empty

modules :: [Text] -> Set Text
modules = Set.fromList
