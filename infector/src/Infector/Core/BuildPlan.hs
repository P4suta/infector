{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Cabal writes the build plan to @cache/plan.json@ in the build directory.
The CLI queries the plan to find the units and components Cabal configured.
Paths stay as cabal writes them, with @/@ between their components, because a core module imports no module below @System@.
-}
module Infector.Core.BuildPlan (
    decodeBuildPlan,
    BuildPlan (..),
    PlanUnit (..),
    UnitId (..),
    PackageSource (..),
    PlanComponent (..),
    ComponentName (..),
    BuildPlanDecodeFailure (..),
    JsonType (..),
    MemberStep (..),
    LocalTestSuite (..),
    localTestSuites,
    testBuildUnits,
    testBuildComponents,
    testBuildComponentsFor,
    LocalUnit (..),
    localUnits,
    owningUnit,
) where

import Data.Aeson (Object, Value, eitherDecodeStrict)
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (isPrefixOf, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down (Down))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.JsonMembers (
    Defect (AbsentMember, FormatDefect, WrongType),
    Fault (Fault),
    JsonType (ArrayType, BooleanType, IntegerType, ObjectType, StringType),
    MemberStep (ArrayElement, MemberKey),
    arrayOf,
    below,
    boolean,
    formatFault,
    member,
    objectOf,
    optionalMember,
    string,
 )

{- | Reads a build plan, leniently: it ignores every member that it doesn't use, and the members that only some units carry may be absent.

The top-level object must hold @compiler-id@, a string, and @install-plan@, an array of objects, the units.
Each unit must hold @id@ and @pkg-name@, both strings.
The strings @type@, @style@, and @dist-dir@ may be absent, and so may @pkg-src@, an object whose @type@ is a string.
A source of the type @local@ gives its @path@ without a final @/.@, and a source of any other type gives that type.

A unit has one of two shapes.
The first holds @component-name@ with the optional members @bin-file@, @depends@, and @exe-depends@ beside it.
The second holds @components@, an object from component names to objects with the same optional members.
The reader gives either shape as a list of components, the second in the order of the names.
Absent dependency lists read as empty.
A unit with both shapes fails with 'BothUnitShapes'.
A unit with neither fails with 'NoUnitShape', apart from a unit of the type @pre-existing@ from the global package database, which carries neither and reads without components.
A component name is @lib@, @lib:@, @flib:@, @exe:@, @test:@, or @bench:@ followed by a nonempty name, or @setup@, and any other name fails with 'UnknownComponentName'.
A missing required member fails with 'MissingPlanMember', and a member of another JSON type fails with 'WrongPlanMemberType'.
When more than one member is at fault, the failure names one of them.
-}
decodeBuildPlan :: ByteString -> Either BuildPlanDecodeFailure BuildPlan
decodeBuildPlan bytes = do
    value <- first (MalformedPlanJson . Text.pack) (eitherDecodeStrict bytes)
    first planFailure (objectOf buildPlan value)

-- | What a build plan says: the id of the compiler, such as @ghc-9.14.1@, and the units of the install plan in the order of the file.
type BuildPlan :: Type
data BuildPlan = BuildPlan
    { planCompilerId :: Text
    , planPlatform :: Maybe Text
    -- ^ Cabal's target as @arch-os@ when both fields are present.
    , planUnits :: [PlanUnit]
    }
    deriving stock (Eq, Show)

-- | The id of a unit, such as @layout-0.1.0.0-inplace@.
type UnitId :: Type
newtype UnitId = UnitId Text
    deriving stock (Eq, Ord, Show)

-- | One unit of the install plan.
type PlanUnit :: Type
data PlanUnit = PlanUnit
    { unitId :: UnitId
    , unitPackageName :: Text
    , unitType :: Maybe Text
    -- ^ The member @type@, such as @configured@ or @pre-existing@.
    , unitStyle :: Maybe Text
    -- ^ The member @style@: @local@ for a package of the project, and @global@ for a package in the store.
    , unitSource :: Maybe PackageSource
    , unitDistDir :: Maybe FilePath
    , unitFlags :: Map Text Bool
    , unitComponents :: [PlanComponent]
    }
    deriving stock (Eq, Show)

-- | Where a unit's package comes from, as the member @pkg-src@ says.
type PackageSource :: Type
data PackageSource
    = -- | A directory of the project, without a final @/.@.
      LocalPackageSource FilePath
    | -- | A source of this other type, such as @repo-tar@.
      OtherPackageSource Text
    deriving stock (Eq, Show)

-- | One component of a unit.
type PlanComponent :: Type
data PlanComponent = PlanComponent
    { componentName :: ComponentName
    , componentBinFile :: Maybe FilePath
    , componentDepends :: [UnitId]
    , componentExeDepends :: [UnitId]
    }
    deriving stock (Eq, Show)

-- | The name of a component, as @plan.json@ writes it.
type ComponentName :: Type
data ComponentName
    = -- | @lib@
      LibraryComponent
    | -- | @lib:\<name\>@
      SubLibraryComponent Text
    | -- | @flib:\<name\>@
      ForeignLibraryComponent Text
    | -- | @exe:\<name\>@
      ExecutableComponent Text
    | -- | @test:\<name\>@
      TestSuiteComponent Text
    | -- | @bench:\<name\>@
      BenchmarkComponent Text
    | -- | @setup@
      SetupComponent
    deriving stock (Eq, Ord, Show)

{- | Why bytes aren't a build plan that the reader accepts.
A path of keys and indices leads from the top-level value to the member at fault, and an empty path names the top-level value itself.
-}
type BuildPlanDecodeFailure :: Type
data BuildPlanDecodeFailure
    = -- | The bytes aren't one JSON value, with the JSON parser's message.
      MalformedPlanJson Text
    | -- | The object at the path lacks the member at the path's end.
      MissingPlanMember [MemberStep]
    | -- | The member at the path holds a value of another JSON type than this one.
      WrongPlanMemberType [MemberStep] JsonType
    | -- | The component name at the path, which isn't one that the reader knows.
      UnknownComponentName [MemberStep] Text
    | -- | The unit at the path holds both @component-name@ and @components@.
      BothUnitShapes [MemberStep]
    | -- | The unit at the path holds neither @component-name@ nor @components@, and its type isn't @pre-existing@.
      NoUnitShape [MemberStep]
    deriving stock (Eq, Show)

-- | A test suite of a local unit.
type LocalTestSuite :: Type
data LocalTestSuite = LocalTestSuite
    { suiteId :: Text
    -- ^ @\<pkg-name\>:test:\<name\>@, the target that names the suite on cabal's command line.
    , suiteExecutable :: Maybe FilePath
    -- ^ The component's @bin-file@.
    , suiteDistDir :: Maybe FilePath
    -- ^ The unit's @dist-dir@.
    }
    deriving stock (Eq, Show)

{- | The test suites of the units whose style is @local@, in the order of the plan and, within a unit, of its components.
A test suite of a unit with any other style, such as a package in the store, never counts.
-}
localTestSuites :: BuildPlan -> [LocalTestSuite]
localTestSuites plan =
    [ LocalTestSuite (unitPackageName unit <> ":test:" <> name) (componentBinFile component) (unitDistDir unit)
    | unit <- planUnits plan
    , isLocal unit
    , component <- unitComponents unit
    , TestSuiteComponent name <- [componentName component]
    ]

-- | Local components built for the test targets, including their build tools.
testBuildComponents :: BuildPlan -> Map (FilePath, Map Text Bool) (Set ComponentName)
testBuildComponents = testBuildComponentsFor Nothing

-- | Keep the dependency closure of every test suite and select its mutable components by package.
testBuildComponentsFor :: Maybe Text -> BuildPlan -> Map (FilePath, Map Text Bool) (Set ComponentName)
testBuildComponentsFor selected plan =
    Map.fromListWith
        Set.union
        [ ((directory, unitFlags unit), Set.fromList (map componentName (unitComponents unit)))
        | unit <- testBuildUnits plan
        , maybe True (== unitPackageName unit) selected
        , Just (LocalPackageSource directory) <- [unitSource unit]
        ]

-- | Local units needed by the test targets, including suites that compile their own copy of a library.
testBuildUnits :: BuildPlan -> [PlanUnit]
testBuildUnits plan = [unit | unit <- planUnits plan, isLocal unit, unitId unit `Set.member` needed]
  where
    dependencies = Map.fromList [(unitId unit, concatMap (\component -> componentDepends component <> componentExeDepends component) (unitComponents unit)) | unit <- planUnits plan]
    targets = [unitId unit | unit <- planUnits plan, isLocal unit, component <- unitComponents unit, TestSuiteComponent _ <- [componentName component]]
    needed = walk Set.empty targets
    walk visited [] = visited
    walk visited (unit : rest)
        | Set.member unit visited = walk visited rest
        | otherwise = walk (Set.insert unit visited) (Map.findWithDefault [] unit dependencies <> rest)

-- | Whether a unit belongs to a package of the project, as its style @local@ says.
isLocal :: PlanUnit -> Bool
isLocal unit = unitStyle unit == Just "local"

-- | A local unit with the directory of its package.
type LocalUnit :: Type
data LocalUnit = LocalUnit
    { localUnitId :: UnitId
    , localPackageName :: Text
    , localSourcePath :: FilePath
    }
    deriving stock (Eq, Show)

-- | The units whose style is @local@ and whose source is a local directory, in the order of the plan.
localUnits :: BuildPlan -> [LocalUnit]
localUnits plan =
    [ LocalUnit (unitId unit) (unitPackageName unit) sourcePath
    | unit <- planUnits plan
    , isLocal unit
    , Just (LocalPackageSource sourcePath) <- [unitSource unit]
    ]

{- | The local unit that owns a file: the unit whose style is @local@ and whose @dist-dir@ is the longest prefix of the file's path.
A path is absolute exactly when it starts with @/@.
An absolute path is never below a relative @dist-dir@, and a relative path is never below an absolute one, even when their components agree.
Paths of the same kind compare by their components between @/@, so a prefix counts only at a directory boundary.
Empty components, such as the one after a final @/@ or between two @/@, don't count.
The @dist-dir@ @/@ is thus a prefix of every absolute path and of no relative path.
An empty @dist-dir@ is the relative path without components, so it's a prefix of every relative path and of no absolute path.
When two @dist-dir@s have the same number of components, the unit that comes first in the plan wins.
It gives nothing when no local unit's @dist-dir@ is such a prefix, also for a unit without a @dist-dir@.
Windows spellings of a path, such as a drive letter or a backslash, are later work.
-}
owningUnit :: BuildPlan -> FilePath -> Maybe UnitId
owningUnit plan path =
    fmap snd . listToMaybe . sortOn (Down . fst) $
        [ (length prefix, unitId unit)
        | unit <- planUnits plan
        , isLocal unit
        , Just distDir <- [unitDistDir unit]
        , isAbsolutePath distDir == isAbsolutePath path
        , let prefix = pathComponents distDir
        , prefix `isPrefixOf` pathComponents path
        ]

-- | Whether a path starts with @/@, which makes it absolute.
isAbsolutePath :: FilePath -> Bool
isAbsolutePath path = "/" `isPrefixOf` path

-- | The components of a path between @/@, without the empty ones.
pathComponents :: FilePath -> [Text]
pathComponents = filter (not . Text.null) . Text.splitOn "/" . Text.pack

buildPlan :: Object -> Either PlanFault BuildPlan
buildPlan members = do
    arch <- optionalMember "arch" string members
    os <- optionalMember "os" string members
    let platform = (\a o -> a <> "-" <> o) <$> arch <*> os
    BuildPlan <$> member "compiler-id" string members <*> pure platform <*> member "install-plan" (arrayOf (objectOf planUnit)) members

planUnit :: Object -> Either PlanFault PlanUnit
planUnit members = unitHeader members <*> planComponents members

-- | The members of a unit apart from its components, as a unit that still needs its components.
unitHeader :: Object -> Either PlanFault ([PlanComponent] -> PlanUnit)
unitHeader members =
    PlanUnit
        <$> member "id" (fmap UnitId . string) members
        <*> member "pkg-name" string members
        <*> optionalMember "type" string members
        <*> optionalMember "style" string members
        <*> optionalMember "pkg-src" (objectOf packageSource) members
        <*> optionalMember "dist-dir" filePath members
        <*> (fromMaybe Map.empty <$> optionalMember "flags" (objectOf readFlags) members)
  where
    readFlags :: Object -> Either PlanFault (Map Text Bool)
    readFlags = Map.traverseWithKey (\key -> first (below (MemberKey key)) . boolean) . KeyMap.toMapText

packageSource :: Object -> Either PlanFault PackageSource
packageSource members = do
    sourceType <- member "type" string members
    if sourceType == "local"
        then LocalPackageSource . withoutFinalDot <$> member "path" string members
        else Right (OtherPackageSource sourceType)
  where
    withoutFinalDot :: Text -> FilePath
    withoutFinalDot path = Text.unpack (fromMaybe path (Text.stripSuffix "/." path))

{- | The components of a unit in one of two shapes.
The first holds the members of one component beside the unit's own members, and the second holds the object @components@.
A unit of the type @pre-existing@, from the global package database, holds neither and has no components.
-}
planComponents :: Object -> Either PlanFault [PlanComponent]
planComponents members = case (KeyMap.member "component-name" members, KeyMap.member "components" members) of
    (True, False) -> pure <$> (member "component-name" knownComponentName members >>= (`planComponent` members))
    (False, True) -> member "components" (objectOf namedComponents) members
    (True, True) -> Left (formatFault BothShapes)
    (False, False) -> do
        unitKind <- optionalMember "type" string members
        if unitKind == Just "pre-existing" then Right [] else Left (formatFault NoShape)

-- | The components of an object from component names to their members, in the ascending order of the names.
namedComponents :: Object -> Either PlanFault [PlanComponent]
namedComponents members = traverse named (KeyMap.toAscList members)
  where
    named :: (Key, Value) -> Either PlanFault PlanComponent
    named (key, value) = first (below (MemberKey (Key.toText key))) $ do
        name <- maybe (Left (formatFault (UnknownName (Key.toText key)))) Right (parseComponentName (Key.toText key))
        objectOf (planComponent name) value

-- | The component with this name and the optional members of the object, whose absent dependency lists read as empty.
planComponent :: ComponentName -> Object -> Either PlanFault PlanComponent
planComponent name members =
    PlanComponent name
        <$> optionalMember "bin-file" filePath members
        <*> dependencies "depends"
        <*> dependencies "exe-depends"
  where
    dependencies :: Text -> Either PlanFault [UnitId]
    dependencies key = fromMaybe [] <$> optionalMember key (arrayOf (fmap UnitId . string)) members

knownComponentName :: Value -> Either PlanFault ComponentName
knownComponentName value = do
    name <- string value
    maybe (Left (formatFault (UnknownName name))) Right (parseComponentName name)

-- | The component that a name of @plan.json@ names, where a kind and a colon come before a nonempty name.
parseComponentName :: Text -> Maybe ComponentName
parseComponentName name = case name of
    "lib" -> Just LibraryComponent
    "setup" -> Just SetupComponent
    _ -> case Text.breakOn ":" name of
        (kind, separatorAndName)
            | Just component <- Text.stripPrefix ":" separatorAndName
            , not (Text.null component) ->
                ($ component) <$> lookup kind namedKinds
        _ -> Nothing
  where
    namedKinds :: [(Text, Text -> ComponentName)]
    namedKinds =
        [ ("lib", SubLibraryComponent)
        , ("flib", ForeignLibraryComponent)
        , ("exe", ExecutableComponent)
        , ("test", TestSuiteComponent)
        , ("bench", BenchmarkComponent)
        ]

-- | A defect of a plan at the end of a path from the value read.
type PlanFault :: Type
type PlanFault = Fault PlanDefect

-- | What's wrong with a value that only the format of a build plan forbids.
type PlanDefect :: Type
data PlanDefect
    = UnknownName Text
    | BothShapes
    | NoShape

planFailure :: PlanFault -> BuildPlanDecodeFailure
planFailure (Fault path defect) = case defect of
    AbsentMember -> MissingPlanMember path
    WrongType jsonType -> WrongPlanMemberType path jsonType
    FormatDefect (UnknownName name) -> UnknownComponentName path name
    FormatDefect BothShapes -> BothUnitShapes path
    FormatDefect NoShape -> NoUnitShape path

filePath :: Value -> Either PlanFault FilePath
filePath value = Text.unpack <$> string value
