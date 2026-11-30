{-# LANGUAGE OverloadedStrings #-}

{- | Sessions that compile fixtures with the plugin, the session files that they read, and the manifests that they must write.
Every expected manifest comes from 'encodeManifest' applied to facts that the test gathers without the plugin.
-}
module PluginSessions (
    plumbing,
    SessionFile (..),
    writeSession,
    writeSessionWithRoot,
    writeSessionFile,
    sessionFileBytes,
    withPlugin,
    expectedManifest,
    manifestOf,
    noCandidates,
    manifestSuffix,
    filesBelow,
    manifestsBelow,
    interfaceOf,
    assertOnlyManifest,
    assertOnlyManifests,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.List (isSuffixOf, sort)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Harness.Session (
    CompileRequest (CompileRequest, requestCoreDump, requestOptimisation, requestOutput, requestOutputDirectory, requestPlugin, requestTargets, requestUnitId),
    CompileResult (resultModules),
    CompiledModule (compiledInterface, compiledName),
    Optimisation,
    Output (NoLink),
    PluginUse (WithPlugin),
 )
import Harness.Workspace (Workspace (workspaceOutput, workspaceRoot, workspaceUnitId))
import Infector.Plugin (identity, plugin)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation, instrumentationMutants, instrumentationRejected, instrumentationSkippedRegions),
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (Instrumented),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    encodeManifest,
 )
import Infector.Protocol.MutantIdentity (parseSourcePath)
import Infector.Protocol.Session (AbsolutePath, encodeSession, parseAbsolutePath, session, sessionDigest, sessionFileName)
import System.Directory (canonicalizePath, doesDirectoryExist, listDirectory)
import System.FilePath ((</>))
import Test.Tasty.HUnit (Assertion, assertFailure, (@?=))

-- | A path below the plumbing fixtures, relative to the plugin package directory, whose top directory is the session root unless a test chooses another.
plumbing :: FilePath -> FilePath
plumbing path = "fixtures" </> "plumbing" </> path

-- | A session file that a test wrote, and its exact bytes.
type SessionFile :: Type
data SessionFile = SessionFile
    { sessionPath :: FilePath
    , sessionBytes :: ByteString
    }

-- | Writes the session whose root is the plumbing fixture directory and whose mutable files are these plumbing fixtures.
writeSession :: Workspace -> [FilePath] -> IO SessionFile
writeSession workspace = writeSessionWithRoot workspace "."

-- | Writes the session whose root is this directory below the plumbing fixtures and whose mutable files are these plumbing fixtures.
writeSessionWithRoot :: Workspace -> FilePath -> [FilePath] -> IO SessionFile
writeSessionWithRoot workspace root mutable = writeSessionFile workspace (plumbing root) (map plumbing mutable)

{- | Writes the session with this root directory and these mutable files, each named relative to the plugin package directory or absolutely.
Every path in it comes from 'canonicalizePath', and the file lies in the workspace root under its content-addressed name.
-}
writeSessionFile :: Workspace -> FilePath -> [FilePath] -> IO SessionFile
writeSessionFile workspace root mutable = do
    bytes <- sessionBytesOf root mutable
    let path = workspaceRoot workspace </> sessionFileName (sessionDigest bytes)
    ByteString.writeFile path bytes
    pure SessionFile{sessionPath = path, sessionBytes = bytes}

-- | The bytes of the session file whose root is the plumbing fixture directory and whose mutable files are these plumbing fixtures.
sessionFileBytes :: [FilePath] -> IO ByteString
sessionFileBytes = sessionBytesOf (plumbing ".") . map plumbing

sessionBytesOf :: FilePath -> [FilePath] -> IO ByteString
sessionBytesOf root mutable = do
    canonicalRoot <- canonical root
    files <- traverse canonical mutable
    either (\rejection -> assertFailure ("the constructor rejects the session of a test: " <> show rejection)) (pure . encodeSession) (session canonicalRoot (Set.fromList files))

canonical :: FilePath -> IO AbsolutePath
canonical path = do
    resolved <- canonicalizePath path
    maybe (assertFailure ("canonicalizePath gave a relative path: " <> resolved)) pure (parseAbsolutePath (Text.pack resolved))

-- | A session that compiles these targets without linking, with the plugin and these options, in the workspace's output directory and with its unit id.
withPlugin :: Workspace -> Optimisation -> [String] -> [FilePath] -> CompileRequest
withPlugin workspace optimisation options targets =
    CompileRequest
        { requestOptimisation = optimisation
        , requestPlugin = WithPlugin plugin options
        , requestOutput = NoLink
        , requestOutputDirectory = workspaceOutput workspace
        , requestUnitId = workspaceUnitId workspace
        , requestTargets = targets
        , requestCoreDump = False
        }

-- | The manifest of an instrumented module without candidates, for the module with this name, this plumbing fixture as its source file, and this source path relative to the session root.
expectedManifest :: Workspace -> SessionFile -> Text -> FilePath -> Text -> IO ByteString
expectedManifest workspace written moduleName fixture relativePath = do
    source <- ByteString.readFile (plumbing fixture)
    manifestOf workspace written moduleName source relativePath noCandidates

-- | The outcome of an instrumented module in which the plugin found no candidate.
noCandidates :: ModuleOutcome
noCandidates = Instrumented Instrumentation{instrumentationMutants = [], instrumentationRejected = [], instrumentationSkippedRegions = []}

{- | The manifest with this outcome for the module with this name, whose source file holds these bytes and has this source path relative to the session root.
It carries the plugin's identity, the digest of the session file's bytes, the workspace's unit id, and the digest of the source bytes.
-}
manifestOf :: Workspace -> SessionFile -> Text -> ByteString -> Text -> ModuleOutcome -> IO ByteString
manifestOf workspace written moduleName source relativePath outcome = do
    path <- either (\rejection -> assertFailure ("the test expects a rejected source path: " <> show rejection)) pure (parseSourcePath relativePath)
    pure . encodeManifest $
        Manifest
            { manifestPlugin = identity
            , manifestSession = sessionDigest (sessionBytes written)
            , manifestUnit = Text.pack (workspaceUnitId workspace)
            , manifestModule = moduleName
            , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = digestOf source}
            , manifestOutcome = outcome
            }

-- | What the plugin appends to a module's interface path to name its manifest.
manifestSuffix :: FilePath
manifestSuffix = ".infector.json"

-- | Every file below the directory in ascending order, or none when the directory doesn't exist.
filesBelow :: FilePath -> IO [FilePath]
filesBelow directory = do
    exists <- doesDirectoryExist directory
    if not exists
        then pure []
        else do
            entries <- sort <$> listDirectory directory
            concat <$> traverse (\entry -> below (directory </> entry)) entries
  where
    below :: FilePath -> IO [FilePath]
    below path = do
        isDirectory <- doesDirectoryExist path
        if isDirectory then filesBelow path else pure [path]

-- | Every manifest below the directory.
manifestsBelow :: FilePath -> IO [FilePath]
manifestsBelow directory = filter (manifestSuffix `isSuffixOf`) <$> filesBelow directory

-- | The interface path that the session's module graph holds for the module with this name.
interfaceOf :: CompileResult -> String -> IO FilePath
interfaceOf result name = case [compiledInterface compiled | compiled <- resultModules result, compiledName compiled == name] of
    [interface] -> pure interface
    found -> assertFailure ("expected one module " <> name <> " in the session's module graph, but found the interfaces " <> show found)

-- | Expects that the output directory holds one manifest, the one beside the interface of the module with this name, and that it holds exactly these bytes.
assertOnlyManifest :: Workspace -> CompileResult -> String -> ByteString -> Assertion
assertOnlyManifest workspace result moduleName expected = assertOnlyManifests workspace result [(moduleName, expected)]

{- | Expects that the output directory holds exactly the manifests beside the interfaces of the modules with these names.
Each of them must hold the bytes given with its module's name.
-}
assertOnlyManifests :: Workspace -> CompileResult -> [(String, ByteString)] -> Assertion
assertOnlyManifests workspace result expected = do
    paths <- traverse (\(moduleName, bytes) -> (\interface -> (interface <> manifestSuffix, bytes)) <$> interfaceOf result moduleName) expected
    manifests <- manifestsBelow (workspaceOutput workspace)
    manifests @?= sort (map fst paths)
    written <- traverse (ByteString.readFile . fst) paths
    written @?= map snd paths
