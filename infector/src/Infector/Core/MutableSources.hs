{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The source files of a package that may be mutable, found in two pure steps.
The first reads the package description, and the second decides with a predicate that says which paths exist, so this module reads no file.
Paths are relative to the package directory, with @/@ between their components.
-}
module Infector.Core.MutableSources (
    componentSources,
    configuredSources,
    configuredPackageSources,
    mayDefinePluginModule,
    testSuiteNames,
    testsBuildLibrary,
    packageContents,
    ComponentSources (..),
    SourceComponent (..),
    PackageDescriptionFailure (..),
    DescriptionError (..),
    mutableSources,
    candidatePaths,
    MutableSources (..),
    LeftOutModule (..),
    LeftOutReason (..),
) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Either (partitionEithers)
import Data.Foldable (find, toList)
import Data.Kind (Type)
import Data.List (isSuffixOf, nub)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Distribution.Compat.NonEmptySet qualified as NonEmptySet
import Distribution.Compiler (AbiTag (NoAbiTag), unknownCompilerInfo)
import Distribution.ModuleName (ModuleName, components)
import Distribution.PackageDescription (
    BuildInfo,
    CondTree,
    Executable,
    GenericPackageDescription,
    Library,
    LibraryName (LMainLibName, LSubLibName),
    PackageDescription,
    TestSuite,
    UnqualComponentName,
    allBuildInfo,
    allLibraries,
    autogenModules,
    buildInfo,
    buildable,
    condExecutables,
    condForeignLibs,
    condLibrary,
    condSubLibraries,
    condTestSuites,
    condTreeComponents,
    condTreeData,
    exeName,
    executables,
    exposedModules,
    flagName,
    foreignLibBuildInfo,
    foreignLibName,
    foreignLibs,
    genPackageFlags,
    hsSourceDirs,
    libBuildInfo,
    libName,
    mkFlagAssignment,
    mkFlagName,
    modulePath,
    otherModules,
    package,
    packageDescription,
    signatures,
    targetBuildDepends,
    testBuildInfo,
    unUnqualComponentName,
 )
import Distribution.PackageDescription.Configuration (finalizePD, flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Parsec (PError (PError), Position (Position), simpleParsec)
import Distribution.Types.ComponentRequestedSpec (ComponentRequestedSpec (ComponentRequestedSpec))
import Distribution.Types.Dependency (Dependency, depLibraries, depPkgName)
import Distribution.Types.DependencySatisfaction (DependencySatisfaction (Satisfied))
import Distribution.Types.PackageId (pkgName)
import Distribution.Utils.Path (getSymbolicPath)

{- | Reads the bytes of a package description with Cabal-syntax and gives the sources of each component whose modules may be mutable.
Those are the libraries, the sub-libraries, the foreign libraries, and the executables, in that order of kinds and, within a kind, in the order of the description.
Test suites and benchmarks give nothing.

The source directories are the union of @hs-source-dirs@ over the component's conditional branches, in the order of the tree.
That order takes the stanza's own directories first and then each conditional's branches depth first, the branch of the condition before its @else@.
It keeps each directory at its first place.
A component without any source directory has the package directory, written @.@.
The modules are the union of @exposed-modules@ and @other-modules@ over the branches, without the modules of @autogen-modules@, which the result keeps apart with the modules of @signatures@.
The main files of an executable are the nonempty @main-is@ of its own stanza and of every conditional branch, in the same union as the modules.
An executable without any @main-is@ has no main file, and the other kinds of components never have one.
A description that Cabal-syntax can't read fails with the errors of Cabal-syntax, which carry their lines and columns.
-}
componentSources :: ByteString -> Either PackageDescriptionFailure [ComponentSources]
componentSources bytes = snd <$> packageContents bytes

-- | Resolve source directories, modules, and main files under the configuration Cabal actually built.
configuredSources :: Maybe Text -> Text -> Map Text Bool -> ByteString -> Either PackageDescriptionFailure [ComponentSources]
configuredSources target compiler flags bytes = fst <$> configuredPackageSources target compiler flags bytes

-- | Whether the package can introduce the same home module that GHC searches for a named plugin.
mayDefinePluginModule :: ByteString -> Either PackageDescriptionFailure Bool
mayDefinePluginModule = fmap (definesPluginModule . flattenPackageDescription) . readDescription

definesPluginModule :: PackageDescription -> Bool
definesPluginModule description =
    any ((== "Infector.Plugin") . moduleText) (concatMap exposedModules (allLibraries description) <> concatMap otherModules (allBuildInfo description))

-- | Resolve the package's mutable components and check whether it defines @Infector.Plugin@ under the selected platform, compiler, and flags.
configuredPackageSources :: Maybe Text -> Text -> Map Text Bool -> ByteString -> Either PackageDescriptionFailure ([ComponentSources], Bool)
configuredPackageSources target compiler flags bytes = do
    description <- readDescription bytes
    platform <- maybe (Left IncompletePackageConfiguration) Right (target >>= simpleParsec . Text.unpack)
    compilerId <- maybe (Left IncompletePackageConfiguration) Right (simpleParsec (Text.unpack compiler))
    let assignments = [(mkFlagName (Text.unpack name), enabled) | (name, enabled) <- Map.toList flags]
        declared = Set.fromList (map flagName (genPackageFlags description))
    unless (declared == Set.fromList (map fst assignments)) (Left IncompletePackageConfiguration)
    -- Cabal has already solved dependencies and fixed every flag in the plan.
    (resolved, _) <-
        first (const IncompletePackageConfiguration) $
            finalizePD (mkFlagAssignment assignments) (ComponentRequestedSpec True False) (const Satisfied) platform (unknownCompilerInfo compilerId NoAbiTag) [] description
    let sources =
            [componentFrom (libraryComponent (libName lib)) librarySources [lib] | lib <- allLibraries resolved]
                <> [componentFrom (ForeignLibrary (nameText (foreignLibName lib))) (buildInfoSources . foreignLibBuildInfo) [lib] | lib <- foreignLibs resolved]
                <> [executableSources (exeName exe) [exe] | exe <- executables resolved]
    pure (sources, definesPluginModule resolved)
  where
    libraryComponent LMainLibName = PublicLibrary
    libraryComponent (LSubLibName name) = SubLibrary (nameText name)

{- | The names of the test suites that a package description declares, in the order of the description.
A description without a test suite gives no name, and a description that Cabal-syntax can't read fails as 'componentSources' fails.
-}
testSuiteNames :: ByteString -> Either PackageDescriptionFailure [Text]
testSuiteNames bytes = fst <$> packageContents bytes

{- | The names of the test suites and the sources of the components from one parse of a package description.
The names are what 'testSuiteNames' gives, and the sources are what 'componentSources' gives, since both take their part of this result.
-}
packageContents :: ByteString -> Either PackageDescriptionFailure ([Text], [ComponentSources])
packageContents bytes = (\description -> (map (nameText . fst) (condTestSuites description), packageSources description)) <$> readDescription bytes

-- | Whether the main library and a test suite depending on it are both buildable and free of conditional branches.
testsBuildLibrary :: ByteString -> Bool
testsBuildLibrary bytes = case readDescription bytes of
    Left _ -> False
    Right description ->
        let name = pkgName (package (packageDescription description))
            dependsOnMain :: Dependency -> Bool
            dependsOnMain dependency = depPkgName dependency == name && NonEmptySet.member LMainLibName (depLibraries dependency)
            usesLibrary :: CondTree variable constraint TestSuite -> Bool
            usesLibrary tree =
                unconditional testBuildInfo tree && any dependsOnMain (targetBuildDepends (testBuildInfo (condTreeData tree)))
         in maybe False (unconditional libBuildInfo) (condLibrary description) && any (usesLibrary . snd) (condTestSuites description)
  where
    unconditional :: (component -> BuildInfo) -> CondTree variable constraint component -> Bool
    unconditional info tree = null (condTreeComponents tree) && buildable (info (condTreeData tree))

-- | Reads the bytes of a package description with Cabal-syntax, whose errors carry their lines and columns.
readDescription :: ByteString -> Either PackageDescriptionFailure GenericPackageDescription
readDescription bytes = case snd (runParseResult (parseGenericPackageDescription bytes)) of
    Left (_, errors) -> Left (UnreadablePackageDescription (fmap descriptionError errors))
    Right description -> Right description
  where
    descriptionError :: PError -> DescriptionError
    descriptionError (PError (Position line column) message) = DescriptionError line column (Text.pack message)

-- | A component's name as text.
nameText :: UnqualComponentName -> Text
nameText name = Text.pack (unUnqualComponentName name)

-- | The sources of the components whose modules may be mutable, in the order of their kinds and, within a kind, of the description.
packageSources :: GenericPackageDescription -> [ComponentSources]
packageSources description =
    [componentFrom PublicLibrary librarySources tree | tree <- toList (condLibrary description)]
        <> [componentFrom (SubLibrary (nameText name)) librarySources tree | (name, tree) <- condSubLibraries description]
        <> [componentFrom (ForeignLibrary (nameText name)) (buildInfoSources . foreignLibBuildInfo) tree | (name, tree) <- condForeignLibs description]
        <> [executableSources name tree | (name, tree) <- condExecutables description]

executableSources :: (Foldable f) => UnqualComponentName -> f Executable -> ComponentSources
executableSources name stanzas =
    (componentFrom (Executable (nameText name)) (buildInfoSources . buildInfo) stanzas)
        { sourcesMainFiles = Set.fromList (filter (not . null) [getSymbolicPath (modulePath stanza) | stanza <- toList stanzas])
        }

-- | The sources that one stanza of a component's tree lists.
type StanzaSources :: Type
data StanzaSources = StanzaSources
    { stanzaDirectories :: [FilePath]
    , stanzaModules :: [ModuleName]
    , stanzaAutogenModules :: [ModuleName]
    , stanzaSignatures :: [ModuleName]
    }

-- | The sources that a stanza's build information lists, which are all the sources of a component without exposed modules and signatures.
buildInfoSources :: BuildInfo -> StanzaSources
buildInfoSources info = StanzaSources (map getSymbolicPath (hsSourceDirs info)) (otherModules info) (autogenModules info) []

librarySources :: Library -> StanzaSources
librarySources library = sources{stanzaModules = exposedModules library <> stanzaModules sources, stanzaSignatures = signatures library}
  where
    sources :: StanzaSources
    sources = buildInfoSources (libBuildInfo library)

{- | The sources of a component, as the union over the stanzas of its tree.
The stanza's own sources come first, then each conditional's branches depth first, the branch of the condition before its @else@.
-}
componentFrom :: (Foldable f) => SourceComponent -> (stanza -> StanzaSources) -> f stanza -> ComponentSources
componentFrom component sourcesOf tree =
    ComponentSources
        { sourcesComponent = component
        , sourcesDirectories = if null directories then ["."] else directories
        , sourcesMainFiles = Set.empty
        , sourcesModules = moduleSet stanzaModules `Set.difference` autogenerated
        , sourcesAutogenModules = autogenerated
        , sourcesSignatures = moduleSet stanzaSignatures
        }
  where
    stanzas :: [StanzaSources]
    stanzas = map sourcesOf (toList tree)

    -- Each directory at its first place.
    directories :: [FilePath]
    directories = nub (concatMap stanzaDirectories stanzas)

    moduleSet :: (StanzaSources -> [ModuleName]) -> Set Text
    moduleSet field = Set.fromList (map moduleText (concatMap field stanzas))

    autogenerated :: Set Text
    autogenerated = moduleSet stanzaAutogenModules

-- | The name of a module as Haskell source writes it, with dots between its components.
moduleText :: ModuleName -> Text
moduleText name = Text.intercalate "." (map Text.pack (components name))

-- | A component whose modules may be mutable.
type SourceComponent :: Type
data SourceComponent
    = -- | The public library, @library@ without a name.
      PublicLibrary
    | -- | @library \<name\>@
      SubLibrary Text
    | -- | @foreign-library \<name\>@
      ForeignLibrary Text
    | -- | @executable \<name\>@
      Executable Text
    deriving stock (Eq, Ord, Show)

-- | The sources of one component, as its package description gives them.
type ComponentSources :: Type
data ComponentSources = ComponentSources
    { sourcesComponent :: SourceComponent
    , sourcesDirectories :: [FilePath]
    -- ^ The source directories in the order of the search for a module.
    , sourcesMainFiles :: Set FilePath
    -- ^ The main files of an executable, each a @main-is@ relative to a source directory.
    , sourcesModules :: Set Text
    -- ^ The names of the modules, without the autogenerated modules.
    , sourcesAutogenModules :: Set Text
    , sourcesSignatures :: Set Text
    }
    deriving stock (Eq, Show)

-- | The description failed to parse or its build configuration could not be resolved.
type PackageDescriptionFailure :: Type
data PackageDescriptionFailure = UnreadablePackageDescription (NonEmpty DescriptionError) | IncompletePackageConfiguration
    deriving stock (Eq, Show)

-- | One error of Cabal-syntax, with the line and the column where it starts, both counted from 1.
type DescriptionError :: Type
data DescriptionError = DescriptionError
    { descriptionErrorLine :: Int
    , descriptionErrorColumn :: Int
    , descriptionErrorMessage :: Text
    }
    deriving stock (Eq, Show)

{- | Decides which source files of these components are mutable, given which paths relative to the package directory exist.

A module @A.B@ has the candidates @A/B.hs@ and @A/B.lhs@ in each source directory.
The candidates follow the order of the directories and, within one directory, @.hs@ comes before @.lhs@, and the first candidate that exists is mutable.
The directory @.@ adds no prefix, and any other directory adds itself without a final @/@ and then a @/@.
The suffixes of the preprocessors are @.hsc@, @.chs@, @.x@, @.y@, @.ly@, @.cpphs@, and @.gc@.
The decision leaves a module without an existing candidate out as 'Preprocessed' when a source directory holds a file with the module's name and such a suffix.
It leaves any other module without a candidate out as 'NotFound'.

Each main file has one candidate in each source directory, in their order, and the decision takes each main file on its own.
A main file without an existing candidate stays out as 'NotFound', whatever its suffix.
Otherwise the suffix of its @main-is@ decides, compared case-sensitively.
A suffix counts when the @main-is@ path ends with its text.
By that rule, @Main.x.hs@ is a Haskell source file, and @Main.hs-boot@ and @app.y/Main@ aren't.
With @.hs@ or @.lhs@, the first existing candidate is mutable.
With the suffix of a preprocessor, the main file stays out as 'Preprocessed'.
With any other suffix or none, as for @main.c@ or @Main@, it stays out as 'NotHaskell'.

The decision leaves the autogenerated modules and the signatures out as 'Autogenerated' and 'Signature'.

Apart from the preceding rule for @.@ and a final @/@, the core never normalizes a directory's spelling, so @./src@ gives @./src/A.hs@.
Two spellings of one directory, such as @src@ and @./src@, give two paths for one file.
The caller identifies a file by its real path.
-}
mutableSources :: (FilePath -> Bool) -> [ComponentSources] -> MutableSources
mutableSources exists sources = MutableSources (Set.fromList paths) (Set.fromList leftOut)
  where
    paths :: [FilePath]
    leftOut :: [LeftOutModule]
    (paths, leftOut) = partitionEithers (concatMap (componentDecisions exists) sources)

-- | The mutable file of each module of a component, or the module that stays out of the mutable set.
componentDecisions :: (FilePath -> Bool) -> ComponentSources -> [Either FilePath LeftOutModule]
componentDecisions exists sources =
    map moduleDecision (Set.toList (sourcesModules sources))
        <> map mainFileDecision (Set.toList (sourcesMainFiles sources))
        <> [Right (LeftOutModule (sourcesComponent sources) name Autogenerated) | name <- Set.toList (sourcesAutogenModules sources)]
        <> [Right (LeftOutModule (sourcesComponent sources) name Signature) | name <- Set.toList (sourcesSignatures sources)]
  where
    moduleDecision :: Text -> Either FilePath LeftOutModule
    moduleDecision name = firstExisting name (candidates name) (if any exists (preprocessed name) then Preprocessed else NotFound)

    -- Existence first, and then the suffix of the main-is.
    mainFileDecision :: FilePath -> Either FilePath LeftOutModule
    mainFileDecision path = case find exists (inDirectories path) of
        Nothing -> Right (leftOut (Text.pack path) NotFound)
        Just candidate -> maybe (Left candidate) (Right . leftOut (Text.pack path)) (mainFileExclusion path)

    -- The first candidate that exists, or else the module of this name with the reason to leave it out.
    firstExisting :: Text -> [FilePath] -> LeftOutReason -> Either FilePath LeftOutModule
    firstExisting name existing reason = maybe (Right (leftOut name reason)) Left (find exists existing)

    leftOut :: Text -> LeftOutReason -> LeftOutModule
    leftOut = LeftOutModule (sourcesComponent sources)

    -- The module's files in each source directory with the suffix of a preprocessor.
    preprocessed :: Text -> [FilePath]
    preprocessed name = [candidate | suffix <- preprocessorSuffixes, candidate <- inDirectories (modulePathOf name <> suffix)]

    -- The directories in their order, and within one directory the suffix .hs before .lhs.
    candidates :: Text -> [FilePath]
    candidates name = [directoryPrefix directory <> modulePathOf name <> suffix | directory <- sourcesDirectories sources, suffix <- haskellSuffixes]

    inDirectories :: FilePath -> [FilePath]
    inDirectories = inSourceDirectories sources

-- | A path relative to a source directory, in each source directory of a component, in the order of the directories.
inSourceDirectories :: ComponentSources -> FilePath -> [FilePath]
inSourceDirectories sources path = [directoryPrefix directory <> path | directory <- sourcesDirectories sources]

{- | Every path that @mutableSources@ may ask about for these components, relative to the package directory, in ascending order without repeats.
They're the candidates of each module with each Haskell suffix and each suffix of a preprocessor in each source directory, and the candidates of each main file.
The campaign asks once which of them exist, so the decision never needs to know about any other path.
-}
candidatePaths :: [ComponentSources] -> [FilePath]
candidatePaths packageComponents = Set.toAscList (Set.fromList (concatMap candidatesOf packageComponents))
  where
    candidatesOf :: ComponentSources -> [FilePath]
    candidatesOf sources =
        [ candidate
        | name <- Set.toList (sourcesModules sources)
        , suffix <- haskellSuffixes <> preprocessorSuffixes
        , candidate <- inSourceDirectories sources (modulePathOf name <> suffix)
        ]
            <> [candidate | mainFile <- Set.toList (sourcesMainFiles sources), candidate <- inSourceDirectories sources mainFile]

-- | Why a main file with an existing candidate stays out, by the suffix that its @main-is@ path ends with, or nothing for a Haskell source file.
mainFileExclusion :: FilePath -> Maybe LeftOutReason
mainFileExclusion path
    | any (`isSuffixOf` path) haskellSuffixes = Nothing
    | any (`isSuffixOf` path) preprocessorSuffixes = Just Preprocessed
    | otherwise = Just NotHaskell

-- | The suffixes of Haskell source files, in the order of the search within one directory.
haskellSuffixes :: [FilePath]
haskellSuffixes = [".hs", ".lhs"]

-- | The suffixes of the files that a preprocessor turns into a module.
preprocessorSuffixes :: [FilePath]
preprocessorSuffixes = [".hsc", ".chs", ".x", ".y", ".ly", ".cpphs", ".gc"]

-- | The path of a module's file below a source directory without a suffix, with a @/@ for each dot of its name.
modulePathOf :: Text -> FilePath
modulePathOf name = Text.unpack (Text.replace "." "/" name)

-- | What a source directory puts before a path below it: nothing for the package directory @.@, and otherwise the directory without a final @/@ and then a @/@.
directoryPrefix :: FilePath -> FilePath
directoryPrefix directory
    | directory == "." = ""
    | otherwise = Text.unpack (fromMaybe text (Text.stripSuffix "/" text)) <> "/"
  where
    text :: Text
    text = Text.pack directory

-- | The mutable files of a package and the modules that stay out of the mutable set.
type MutableSources :: Type
data MutableSources = MutableSources
    { mutablePaths :: Set FilePath
    -- ^ The mutable files, relative to the package directory.
    , leftOutModules :: Set LeftOutModule
    }
    deriving stock (Eq, Show)

-- | A module, or a main file, of a component that stays out of the mutable set.
type LeftOutModule :: Type
data LeftOutModule = LeftOutModule
    { leftOutComponent :: SourceComponent
    , leftOutName :: Text
    -- ^ The module's name, or the path of the main file as @main-is@ gives it.
    , leftOutReason :: LeftOutReason
    }
    deriving stock (Eq, Ord, Show)

-- | Why a module, or a main file, stays out of the mutable set.
type LeftOutReason :: Type
data LeftOutReason
    = -- | @autogenerated@: the description lists the module in @autogen-modules@.
      Autogenerated
    | -- | @signature@: the description lists the module in @signatures@.
      Signature
    | -- | @preprocessed@: a source directory holds the module only with the suffix of a preprocessor, or the main file has such a suffix.
      Preprocessed
    | -- | @not found@: no source directory holds the module or the main file.
      NotFound
    | -- | @not haskell@: the main file isn't a Haskell source file.
      NotHaskell
    deriving stock (Eq, Ord, Show)
