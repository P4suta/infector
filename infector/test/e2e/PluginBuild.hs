{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The local build of @infector-plugin@ registered for the running test suite.
Cabal builds the plugin first because the suite depends on it.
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
import System.Environment (getExecutablePath)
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

{- | Finds the nearest ancestor of the running executable that holds @cache/plan.json@.
The plan must name the executable as the local @infector-e2e@ suite and list one local @infector-plugin@ library registered in @packagedb/<compiler-id>@.
-}
locatePluginBuild :: IO PluginBuild
locatePluginBuild = do
    suiteExecutable <- getExecutablePath >>= canonicalizePath
    candidates <- filterM (doesFileExist . planFile) (ancestors suiteExecutable)
    buildDirectory <- case candidates of
        nearest : _ -> pure nearest
        [] -> assertFailure ("no ancestor of " <> suiteExecutable <> " holds cache/plan.json")
    plan <- eitherDecodeFileStrict (planFile buildDirectory) >>= either (assertFailure . undecodable buildDirectory) pure
    let suites = filter (isLocalComponent "infector" "test:infector-e2e") (planUnits plan)
    suiteBinaries <- traverse canonicalizePath (mapMaybe unitBinFile suites)
    unless (any (equalFilePath suiteExecutable) suiteBinaries) . assertFailure $
        planFile buildDirectory <> " does not list " <> suiteExecutable <> " as the local infector-e2e executable"
    pluginUnit <- case filter (isLocalComponent "infector-plugin" "lib") (planUnits plan) of
        [single] -> pure (unitId single)
        found -> assertFailure (planFile buildDirectory <> " lists " <> show (map unitId found) <> " instead of one local infector-plugin library")
    packageDb <- canonicalizePath (buildDirectory </> "packagedb" </> planCompilerId plan)
    registered <- doesFileExist (packageDb </> pluginUnit <.> "conf")
    unless registered . assertFailure $ "the package database " <> packageDb <> " holds no registration of " <> pluginUnit
    pure (PluginBuild packageDb pluginUnit)
  where
    planFile :: FilePath -> FilePath
    planFile directory = directory </> "cache" </> "plan.json"

    undecodable :: FilePath -> String -> String
    undecodable directory reason = "cannot read the build plan " <> planFile directory <> ": " <> reason

    isLocalComponent :: String -> String -> PlanUnit -> Bool
    isLocalComponent package component unit =
        unitPackageName unit == package && unitComponentName unit == Just component && unitStyle unit == Just "local"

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
    , unitBinFile :: Maybe FilePath
    }

instance FromJSON PlanUnit where
    parseJSON = withObject "install-plan unit" $ \unit ->
        PlanUnit
            <$> unit .: "id"
            <*> unit .: "pkg-name"
            <*> unit .:? "component-name"
            <*> unit .:? "style"
            <*> unit .:? "bin-file"
