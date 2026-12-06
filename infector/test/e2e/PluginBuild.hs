{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The build of @infector-plugin@ that cabal made for this suite, which cabal builds and registers first because the suite depends on it.
The suite finds it through its own dist directory, which cabal passes in @HASKELL_DIST_DIR@.
-}
module PluginBuild (
    BuildPlan (planCompilerId),
    PluginBuild (..),
    locatePluginBuild,
) where

import Control.Monad (filterM, unless)
import Data.Aeson (FromJSON (parseJSON), eitherDecodeFileStrict, withObject, (.:), (.:?))
import Data.Kind (Type)
import Data.Maybe (mapMaybe)
-- The dependency on the plugin, which this import keeps in use, makes cabal build and register it before the suite runs.
import Infector.Plugin ()
import System.Directory (canonicalizePath, doesFileExist)
import System.Environment (lookupEnv)
import System.FilePath (equalFilePath, takeDirectory, (<.>), (</>))
import Test.Tasty.HUnit (assertFailure)

-- | What GHC needs to load the plugin from that build.
type PluginBuild :: Type
data PluginBuild = PluginBuild
    { pluginPackageDb :: FilePath
    -- ^ The canonical path of the in-place package database of the build directory.
    , pluginUnitId :: String
    }
    deriving stock (Show)

{- | Finds the build directory as the nearest ancestor of this suite's dist directory that holds @cache/plan.json@.
Cabal names a dist directory relative to the package directory where it runs the suite, or absolutely.
The plan must list that dist directory and exactly one local library unit of @infector-plugin@, whose registration must exist in @packagedb/<compiler-id>@.
-}
locatePluginBuild :: IO PluginBuild
locatePluginBuild = do
    distDir <- lookupEnv "HASKELL_DIST_DIR" >>= maybe (assertFailure missingDistDir) pure
    suiteDistDir <- canonicalizePath distDir
    candidates <- filterM (doesFileExist . planFile) (ancestors suiteDistDir)
    buildDirectory <- case candidates of
        nearest : _ -> pure nearest
        [] -> assertFailure ("no ancestor of HASKELL_DIST_DIR " <> suiteDistDir <> " holds cache/plan.json")
    plan <- eitherDecodeFileStrict (planFile buildDirectory) >>= either (assertFailure . undecodable buildDirectory) pure
    planDistDirs <- traverse canonicalizePath (mapMaybe unitDistDir (planUnits plan))
    unless (any (equalFilePath suiteDistDir) planDistDirs) . assertFailure $
        planFile buildDirectory <> " lists no unit with the dist directory " <> suiteDistDir
    pluginUnit <- case filter isPluginLibrary (planUnits plan) of
        [single] -> pure (unitId single)
        found -> assertFailure (planFile buildDirectory <> " lists " <> show (map unitId found) <> " instead of one local infector-plugin library")
    packageDb <- canonicalizePath (buildDirectory </> "packagedb" </> planCompilerId plan)
    registered <- doesFileExist (packageDb </> pluginUnit <.> "conf")
    unless registered . assertFailure $ "the package database " <> packageDb <> " holds no registration of " <> pluginUnit
    pure (PluginBuild packageDb pluginUnit)
  where
    missingDistDir :: String
    missingDistDir = "HASKELL_DIST_DIR is not set; run this suite through cabal test, which sets it to the suite's dist directory"

    planFile :: FilePath -> FilePath
    planFile directory = directory </> "cache" </> "plan.json"

    undecodable :: FilePath -> String -> String
    undecodable directory reason = "cannot read the build plan " <> planFile directory <> ": " <> reason

    isPluginLibrary :: PlanUnit -> Bool
    isPluginLibrary unit =
        unitPackageName unit == "infector-plugin" && unitComponentName unit == Just "lib" && unitStyle unit == Just "local"

-- | The ancestors of a path, nearest first, up to but excluding the root.
ancestors :: FilePath -> [FilePath]
ancestors path = takeWhile (\directory -> takeDirectory directory /= directory) (drop 1 (iterate takeDirectory path))

-- | The part of cabal's @plan.json@ that locates the plugin.
type BuildPlan :: Type
data BuildPlan = BuildPlan
    { planCompilerId :: String
    , planUnits :: [PlanUnit]
    }

instance FromJSON BuildPlan where
    parseJSON = withObject "plan.json" $ \plan -> BuildPlan <$> plan .: "compiler-id" <*> plan .: "install-plan"

-- | One unit of the install plan, whose fields other than its id and package name only some units carry.
type PlanUnit :: Type
data PlanUnit = PlanUnit
    { unitId :: String
    , unitPackageName :: String
    , unitComponentName :: Maybe String
    , unitStyle :: Maybe String
    , unitDistDir :: Maybe FilePath
    }

instance FromJSON PlanUnit where
    parseJSON = withObject "install-plan unit" $ \unit ->
        PlanUnit
            <$> unit .: "id"
            <*> unit .: "pkg-name"
            <*> unit .:? "component-name"
            <*> unit .:? "style"
            <*> unit .:? "dist-dir"
