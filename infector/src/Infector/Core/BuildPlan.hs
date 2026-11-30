{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The reader of the build plan that cabal writes to @<builddir>/cache/plan.json@, and the queries that the CLI asks of a plan.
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
    LocalTestSuite (..),
    localTestSuites,
    LocalUnit (..),
    localUnits,
    owningUnit,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.Text (Text)
import Infector.Core.ManifestFile (JsonType, MemberStep)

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
decodeBuildPlan _ = Left (UnknownComponentName [] "")

-- | What a build plan says: the id of the compiler, such as @ghc-9.14.1@, and the units of the install plan in the order of the file.
type BuildPlan :: Type
data BuildPlan = BuildPlan
    { planCompilerId :: Text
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
localTestSuites _ = [LocalTestSuite "" Nothing Nothing]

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
localUnits _ = [LocalUnit (UnitId "") "" ""]

{- | The local unit that owns a file: the unit whose style is @local@ and whose @dist-dir@ is the longest prefix of the file's path.
Paths compare by their components between @/@, so a prefix counts only at a directory boundary, and empty components, such as the one after a final @/@, don't count.
It gives nothing when no local unit's @dist-dir@ is such a prefix, also for a unit without a @dist-dir@.
-}
owningUnit :: BuildPlan -> FilePath -> Maybe UnitId
owningUnit _ _ = Just (UnitId "")
