{-# LANGUAGE OverloadedStrings #-}

{- | The rule that keeps the @ghc@ library out of the components that must build without it.
The command-line tool serves every supported GHC version with one executable, and the plugin's protocol and fast suite compile with boot packages alone.
-}
module Infector.Policy.GhcFreeComponents (ghcFreeDiagnostic) where

import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (nub)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Distribution.PackageDescription (
    BuildInfo,
    CondTree,
    GenericPackageDescription,
    UnqualComponentName,
    benchmarkBuildInfo,
    buildInfo,
    condBenchmarks,
    condExecutables,
    condForeignLibs,
    condLibrary,
    condSubLibraries,
    condTestSuites,
    depPkgName,
    foreignLibBuildInfo,
    libBuildInfo,
    package,
    packageDescription,
    pkgName,
    targetBuildDepends,
    testBuildInfo,
    unPackageName,
    unUnqualComponentName,
 )
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Parsec (PError (PError), Position (Position))
import Infector.Policy.Gate (Diagnostic (Diagnostic))

{- | The diagnostic of a package description that lists a package where the rule forbids it, or nothing when the description passes the rule.

The rule reads the description with Cabal-syntax and looks at direct dependencies alone.
Those are the packages in each component's @build-depends@, as the union over all its conditional branches and with its common stanzas in place.
In the package @infector-plugin@, only @library ghc-api@ and @test-suite infector-plugin-compile-test@ may list @ghc@.
In the package @infector@, no component may list @ghc@.
There, no library, foreign library, or executable may list any library of @infector-plugin@, while test suites and benchmarks may.
The rule refuses a description that Cabal-syntax can't read, and the description of any other package, so a renamed package can't leave the rule unnoticed.
The diagnostic gives each forbidden dependency a line that names the component by its stanza header and the package that it lists.
The header of the public library is @library@, and the header of another component is its kind and name, such as @library protocol@.
-}
ghcFreeDiagnostic :: ByteString -> Maybe Diagnostic
ghcFreeDiagnostic bytes = case snd (runParseResult (parseGenericPackageDescription bytes)) of
    Left (_, errors) -> Just (Diagnostic (Text.unlines (map unreadable (toList errors))))
    Right description -> Diagnostic . Text.unlines . toList <$> nonEmpty (forbiddenDependencies description)

-- | One line that gives the position and the message of an error of Cabal-syntax.
unreadable :: PError -> Text
unreadable (PError (Position line column) message) =
    "Cabal-syntax can't read the description at line "
        <> Text.pack (show line)
        <> ", column "
        <> Text.pack (show column)
        <> ": "
        <> Text.unwords (Text.words (Text.pack message))

{- | One line for each component and package that the rule forbids it to list.
The description of a package outside the rule gives one line that names the package.
-}
forbiddenDependencies :: GenericPackageDescription -> [Text]
forbiddenDependencies description = case Text.pack (unPackageName (pkgName (package (packageDescription description)))) of
    "infector-plugin" -> refusals forbiddenInPlugin
    "infector" -> refusals forbiddenInTool
    otherPackage -> ["the description names the package " <> otherPackage <> ", but the rule covers only infector and infector-plugin"]
  where
    refusals :: (Component -> Text -> Bool) -> [Text]
    refusals forbidden =
        [ componentHeader component <> " lists " <> listedPackage
        | component <- components description
        , listedPackage <- componentPackages component
        , forbidden component listedPackage
        ]

-- | Whether the rule forbids a component of @infector-plugin@ to list a package.
forbiddenInPlugin :: Component -> Text -> Bool
forbiddenInPlugin component listedPackage =
    listedPackage == "ghc" && componentHeader component `notElem` ["library ghc-api", "test-suite infector-plugin-compile-test"]

-- | Whether the rule forbids a component of @infector@ to list a package.
forbiddenInTool :: Component -> Text -> Bool
forbiddenInTool (Component kind _ _) listedPackage =
    listedPackage == "ghc" || (listedPackage == "infector-plugin" && not (mayListPlugin kind))

{- | Whether a component of this kind in @infector@ may list a library of @infector-plugin@.
Test suites and benchmarks may list one.
-}
mayListPlugin :: ComponentKind -> Bool
mayListPlugin kind = case kind of
    LibraryKind -> False
    ForeignLibraryKind -> False
    ExecutableKind -> False
    TestSuiteKind -> True
    BenchmarkKind -> True

-- | What a component is, as the keyword that starts the header of its stanza says, such as @library@ or @test-suite@.
type ComponentKind :: Type
data ComponentKind = LibraryKind | ForeignLibraryKind | ExecutableKind | TestSuiteKind | BenchmarkKind

-- | A component by its kind and its name, which the public library lacks, with the packages that it lists, each once.
type Component :: Type
data Component = Component ComponentKind (Maybe Text) [Text]

componentHeader :: Component -> Text
componentHeader (Component kind name _) = Text.unwords (keyword : toList name)
  where
    keyword :: Text
    keyword = case kind of
        LibraryKind -> "library"
        ForeignLibraryKind -> "foreign-library"
        ExecutableKind -> "executable"
        TestSuiteKind -> "test-suite"
        BenchmarkKind -> "benchmark"

componentPackages :: Component -> [Text]
componentPackages (Component _ _ packages) = packages

-- | Every component of the description, in the order of the kinds and, within a kind, in the order of the description.
components :: GenericPackageDescription -> [Component]
components description =
    [Component LibraryKind Nothing (listedPackages libBuildInfo tree) | tree <- toList (condLibrary description)]
        <> named LibraryKind libBuildInfo (condSubLibraries description)
        <> named ForeignLibraryKind foreignLibBuildInfo (condForeignLibs description)
        <> named ExecutableKind buildInfo (condExecutables description)
        <> named TestSuiteKind testBuildInfo (condTestSuites description)
        <> named BenchmarkKind benchmarkBuildInfo (condBenchmarks description)
  where
    named :: ComponentKind -> (stanza -> BuildInfo) -> [(UnqualComponentName, CondTree variable constraint stanza)] -> [Component]
    named kind info stanzas = [Component kind (Just (Text.pack (unUnqualComponentName name))) (listedPackages info tree) | (name, tree) <- stanzas]

-- | The packages that the @build-depends@ of a component lists in any branch of its tree, each once.
listedPackages :: (stanza -> BuildInfo) -> CondTree variable constraint stanza -> [Text]
listedPackages info tree = nub [Text.pack (unPackageName (depPkgName dependency)) | stanza <- toList tree, dependency <- targetBuildDepends (info stanza)]
