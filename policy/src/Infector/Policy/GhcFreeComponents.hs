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
import Distribution.Types.Dependency (depLibraries)
import Distribution.Types.LibraryName (LibraryName (LMainLibName, LSubLibName))
import Infector.Policy.Gate (Diagnostic (Diagnostic))

{- | The diagnostic of a package description that lists a package where the rule forbids it, or nothing when the description passes the rule.

The rule reads the description with Cabal-syntax and looks at the direct entries of each component alone.
Those are the entries of its @build-depends@, as the union over all its conditional branches and with its common stanzas in place.
An entry names a package, and an entry of @infector-plugin@ names one or more of its libraries: the public library, @ghc-api@, or @protocol@.
Each library that one entry names counts as an entry of its own.
The internal library @ghc-api@ holds the plugin's code that uses the @ghc@ library, and the public library bundles it.
An entry of either of them thus counts like an entry of @ghc@.
The rule knows a component by its kind and its name together, so a component of another kind with the name of an allowed one gets no allowance.

Today the components that may hold each of the three entries are these, and no other component of either package may hold one:

* @ghc@: @library ghc-api@ and @test-suite infector-plugin-compile-test@ of @infector-plugin@.
* @infector-plugin:ghc-api@: the public @library@ and @test-suite infector-plugin-compile-test@ of @infector-plugin@.
* The public library @infector-plugin@: @test-suite infector-plugin-compile-test@ of @infector-plugin@ and @test-suite infector-e2e@ of @infector@.

In the package @infector@, no library, foreign library, or executable may list any library of @infector-plugin@.
There, test suites and benchmarks may list every other library of @infector-plugin@, which today is @protocol@ alone.
Such a library may itself list neither @ghc@ nor @ghc-api@ nor the public library, so it keeps @ghc@ out as well.
The rule refuses a description that Cabal-syntax can't read, and the description of any other package, so a renamed package can't leave the rule unnoticed.
The diagnostic gives each forbidden entry a line that names the component by its stanza header and then, after @ lists @, the entry.
The header of the public library is @library@, and the header of another component is its kind and name, such as @library protocol@.
The entry is @ghc@, @infector-plugin@ for the public library, or the package and the library joined by a colon, such as @infector-plugin:ghc-api@.
An entry that names more than one library gives one line for each library that the component may not list.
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

-- | Whether the rule forbids a component of @infector-plugin@ to list an entry.
forbiddenInPlugin :: Component -> Text -> Bool
forbiddenInPlugin component entry = case entry of
    "ghc" -> header `notElem` ["library ghc-api", compileSuite]
    "infector-plugin:ghc-api" -> header `notElem` ["library", compileSuite]
    "infector-plugin" -> header /= compileSuite
    _ -> False
  where
    header :: Text
    header = componentHeader component

    compileSuite :: Text
    compileSuite = "test-suite infector-plugin-compile-test"

{- | Whether the rule forbids a component of @infector@ to list an entry.
Neither @ghc@ nor @infector-plugin:ghc-api@ may stand anywhere, and the public library only in @test-suite infector-e2e@.
Another library of @infector-plugin@ may stand only in a component of a kind for which 'mayListPlugin' holds.
-}
forbiddenInTool :: Component -> Text -> Bool
forbiddenInTool component@(Component kind _ _) entry = case entry of
    "ghc" -> True
    "infector-plugin:ghc-api" -> True
    "infector-plugin" -> componentHeader component /= "test-suite infector-e2e"
    _ -> "infector-plugin:" `Text.isPrefixOf` entry && not (mayListPlugin kind)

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
    [Component LibraryKind Nothing (listedEntries libBuildInfo tree) | tree <- toList (condLibrary description)]
        <> named LibraryKind libBuildInfo (condSubLibraries description)
        <> named ForeignLibraryKind foreignLibBuildInfo (condForeignLibs description)
        <> named ExecutableKind buildInfo (condExecutables description)
        <> named TestSuiteKind testBuildInfo (condTestSuites description)
        <> named BenchmarkKind benchmarkBuildInfo (condBenchmarks description)
  where
    named :: ComponentKind -> (stanza -> BuildInfo) -> [(UnqualComponentName, CondTree variable constraint stanza)] -> [Component]
    named kind info stanzas = [Component kind (Just (Text.pack (unUnqualComponentName name))) (listedEntries info tree) | (name, tree) <- stanzas]

{- | The entries that the @build-depends@ of a component lists in any branch of its tree, each once, one for each library that an entry names.
A package's public library reads as the package's name, and another library as the package's name and the library's joined by a colon.
-}
listedEntries :: (stanza -> BuildInfo) -> CondTree variable constraint stanza -> [Text]
listedEntries info tree =
    nub
        [ entryOf (Text.pack (unPackageName (depPkgName dependency))) library
        | stanza <- toList tree
        , dependency <- targetBuildDepends (info stanza)
        , library <- toList (depLibraries dependency)
        ]
  where
    entryOf :: Text -> LibraryName -> Text
    entryOf packageName library = case library of
        LMainLibName -> packageName
        LSubLibName name -> packageName <> ":" <> Text.pack (unUnqualComponentName name)
