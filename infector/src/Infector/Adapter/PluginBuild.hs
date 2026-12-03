{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Infector.Adapter.PluginBuild (provisionPlugin) where

import Control.Monad (forM_)
import Data.Aeson (eitherDecodeStrict, withObject, (.:))
import Data.Aeson.Types (Parser, Value, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.Adapter.PluginSources (embedPluginSources)
import Infector.Core.BuildPlan (BuildPlan (planCompilerId, planUnits), ComponentName (LibraryComponent), PlanComponent (componentName), PlanUnit (unitComponents, unitId, unitPackageName, unitStyle), UnitId (UnitId), decodeBuildPlan)
import Infector.Core.CommandLine (PluginLocation (PluginLocation))
import Infector.Core.Workspace (buildDirectory)
import System.Directory (XdgDirectory (XdgCache), createDirectoryIfMissing, doesFileExist, getXdgDirectory)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (takeDirectory, (<.>), (</>))
import System.Posix.Temp (mkdtemp)
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)

pluginSources :: [(FilePath, ByteString)]
pluginSources = $(embedPluginSources)

provisionPlugin :: FilePath -> IO (Either Text PluginLocation)
provisionPlugin root = do
    (status, output, _) <- readCreateProcessWithExitCode ((proc "cabal" ["path", "--compiler-info", "--output-format=json", "--builddir=" <> buildDirectory root]){cwd = Just root}) ""
    case (status, eitherDecodeStrict (encodeUtf8 (Text.pack output)) >>= parseEither compilerInfo) of
        (ExitSuccess, Right (compiler, _abi)) -> do
            cache <- getXdgDirectory XdgCache "infector"
            createDirectoryIfMissing True cache
            directory <- mkdtemp (cache </> "plugin-XXXXXX")
            buildPlugin compiler directory
        _ -> pure (Left "expected Cabal 3.16.1.0 and GHC 9.14.1 from cabal path --compiler-info")

compilerInfo :: Value -> Parser (FilePath, Text)
compilerInfo = withObject "cabal path" $ \info -> do
    compiler <- info .: "compiler"
    version <- compiler .: "id"
    cabalVersion <- info .: "cabal-version"
    if version == ("ghc-9.14.1" :: Text) && cabalVersion == ("3.16.1.0" :: Text)
        then (,) <$> compiler .: "path" <*> compiler .: "abi-tag"
        else fail "unsupported toolchain"

buildPlugin :: FilePath -> FilePath -> IO (Either Text PluginLocation)
buildPlugin compiler directory = do
    forM_ pluginSources $ \(path, bytes) -> do
        createDirectoryIfMissing True (takeDirectory (directory </> path))
        ByteString.writeFile (directory </> path) bytes
    let config = directory </> "cabal.config"
        project = directory </> "cabal.project"
        dist = directory </> "dist"
    ByteString.writeFile config "active-repositories: :none\n"
    ByteString.writeFile project "packages: .\nactive-repositories: :none\n"
    (status, _, _) <- readCreateProcessWithExitCode ((proc "cabal" ["--config-file=" <> config, "build", "lib:infector-plugin", "--offline", "--project-file=" <> project, "--builddir=" <> dist, "--with-compiler=" <> compiler]){cwd = Just directory}) ""
    case status of
        ExitSuccess -> registration dist
        _ -> pure (Left "the offline build of lib:infector-plugin failed")

registration :: FilePath -> IO (Either Text PluginLocation)
registration dist = do
    bytes <- ByteString.readFile (dist </> "cache" </> "plan.json")
    case decodeBuildPlan bytes of
        Right plan
            | [unit] <- [unitId u | u <- planUnits plan, unitPackageName u == "infector-plugin", unitStyle u == Just "local", any ((== LibraryComponent) . componentName) (unitComponents u)] -> do
                let db = dist </> "packagedb" </> Text.unpack (planCompilerId plan)
                    UnitId name = unit
                registered <- doesFileExist (db </> Text.unpack name <.> "conf")
                pure $ if registered then Right (PluginLocation db unit) else Left "missing plugin package registration"
        _ -> pure (Left "the offline build plan did not identify one plugin library")
