{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Infector.Adapter.PluginBuild (projectCompilerPath, provisionPlugin, registeredPluginLibrary) where

import Control.Exception (mask, onException, tryJust)
import Control.Monad (filterM, forM_, guard)
import Data.Aeson (eitherDecodeStrict, withObject, (.:))
import Data.Aeson.Types (Parser, Value, parseEither)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.List (dropWhileEnd)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Version (showVersion)
import Distribution.InstalledPackageInfo (hsLibraries, installedUnitId, libraryDynDirs, parseInstalledPackageInfo)
import Distribution.Types.UnitId (unUnitId)
import GHC.IO.Handle.Lock (LockMode (ExclusiveLock), hLock)
import Infector.Adapter.PluginSources (embedPluginSources)
import Infector.Core.BuildPlan (BuildPlan (planCompilerId, planUnits), ComponentName (LibraryComponent), PlanComponent (componentName), PlanUnit (unitComponents, unitId, unitPackageName, unitStyle), UnitId (UnitId), decodeBuildPlan)
import Infector.Core.CommandLine (PluginLocation (PluginLocation))
import Infector.Core.Workspace (buildDirectory)
import Infector.Protocol.Digest (digestOf, renderDigest)
import Infector.Protocol.SourceTree (sourceTreeDigest)
import System.Directory (XdgDirectory (XdgCache), canonicalizePath, createDirectoryIfMissing, createDirectoryLink, doesFileExist, findExecutablesInDirectories, getXdgDirectory, removeDirectoryRecursive, renameFile)
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (takeDirectory, (<.>), (</>))
import System.IO (IOMode (ReadWriteMode), withFile)
import System.IO.Error (isDoesNotExistError)
import System.Info (fullCompilerVersion, os)
import System.Posix.Temp (mkdtemp)
import System.Process (CreateProcess (cwd), proc, readCreateProcessWithExitCode)

pluginSources :: [(FilePath, ByteString)]
pluginSources = $(embedPluginSources)

-- | Locate the shared object of the exact registered unit, expanding any package database variables.
registeredPluginLibrary :: FilePath -> PluginLocation -> IO (Either Text FilePath)
registeredPluginLibrary root (PluginLocation database (UnitId unit)) = do
    compiler <- projectCompilerPath root
    (libStatus, outputLibDir, _) <- readCreateProcessWithExitCode (proc compiler ["--print-libdir"]){cwd = Just root} ""
    let libDir = dropWhileEnd (`elem` ['\r', '\n']) outputLibDir
        directories = [takeDirectory libDir </> "bin" | libStatus == ExitSuccess, not (null libDir)] <> [takeDirectory compiler]
    tools <- findExecutablesInDirectories directories "ghc-pkg"
    let packageTool = case tools of
            tool : _ -> tool
            [] -> "ghc-pkg"
    (status, output, _) <- readCreateProcessWithExitCode (proc packageTool ["--no-user-package-db", "--package-db=" <> database, "--ipid", "--expand-pkgroot", "describe", Text.unpack unit]){cwd = Just root} ""
    case (status, parseInstalledPackageInfo (encodeUtf8 (Text.pack output))) of
        (ExitSuccess, Right (_, info)) | unUnitId (installedUnitId info) == Text.unpack unit -> do
            let extension :: String
                extension = if os == "darwin" then "dylib" else "so"
                candidates = [directory </> ("lib" <> name <> "-ghc" <> showVersion fullCompilerVersion) <.> extension | directory <- libraryDynDirs info, name <- hsLibraries info]
            found <- filterM doesFileExist candidates
            pure $ case found of
                path : _ -> Right path
                [] -> Left ("no shared library for registered unit " <> unit)
        _ -> pure (Left ("cannot read the registration for unit " <> unit))

-- | Cabal selects the compiler even when the caller supplies a plugin registration.
projectCompilerPath :: FilePath -> IO FilePath
projectCompilerPath root = maybe (fail "cabal path did not identify a compiler") pure =<< queryCompiler root path
  where
    path :: Value -> Parser FilePath
    path = withObject "cabal path" $ \info -> info .: "compiler" >>= (.: "path")

queryCompiler :: FilePath -> (Value -> Parser a) -> IO (Maybe a)
queryCompiler root parse = do
    (status, output, _) <- readCreateProcessWithExitCode ((proc "cabal" ["path", "--compiler-info", "--output-format=json", "--builddir=" <> buildDirectory root, "--project-dir=."]){cwd = Just root}) ""
    pure $ case (status, eitherDecodeStrict (encodeUtf8 (Text.pack output)) >>= parseEither parse) of
        (ExitSuccess, Right info) -> Just info
        _ -> Nothing

provisionPlugin :: FilePath -> IO (Either Text PluginLocation)
provisionPlugin root =
    queryCompiler root compilerInfo >>= \case
        Just (compiler, abi) -> cachedPlugin compiler abi
        Nothing -> pure (Left "expected Cabal 3.16.1.0 and GHC 9.14.1 from cabal path --compiler-info")

cachedPlugin :: FilePath -> Text -> IO (Either Text PluginLocation)
cachedPlugin compiler abi = do
    cache <- getXdgDirectory XdgCache "infector"
    let sources = sourceTreeDigest (Map.fromList [(Text.pack path, bytes) | (path, bytes) <- pluginSources])
        key = cache </> Text.unpack (renderDigest sources) </> Text.unpack (renderDigest (digestOf (encodeUtf8 abi)))
        ready = key </> "ready"
    createDirectoryIfMissing True key
    withFile (key </> "build.lock") ReadWriteMode $ \lock -> do
        hLock lock ExclusiveLock
        cached <- tryJust (guard . isDoesNotExistError) $ do
            attempt <- canonicalizePath ready
            registration (attempt </> "dist")
        case cached of
            Right (Right location) -> pure (Right location)
            _ -> mask $ \restore -> do
                attempt <- mkdtemp (key </> "build-XXXXXX")
                result <- restore (buildPlugin compiler attempt) `onException` removeDirectoryRecursive attempt
                case result of
                    Left _ -> removeDirectoryRecursive attempt
                    Right _ -> do
                        let pending = attempt </> "ready"
                        (createDirectoryLink attempt pending >> renameFile pending ready) `onException` removeDirectoryRecursive attempt
                pure result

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
                registered <- and <$> traverse doesFileExist [db </> Text.unpack name <.> "conf", db </> "package.cache"]
                pure $ if registered then Right (PluginLocation db unit) else Left "missing plugin package registration"
        _ -> pure (Left "the offline build plan did not identify one plugin library")
