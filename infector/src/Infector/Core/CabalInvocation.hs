{-# LANGUAGE DerivingStrategies #-}

{- | The arguments of the one @cabal@ invocation that builds the instrumented tree and captures the environment of each test suite.
The compiler flags of the plugin are the only footprint in the user's build, each passed as its own @--ghc-option@.
-}
module Infector.Core.CabalInvocation (
    CabalTestRequest (..),
    cabalTestArguments,
    cabalBuildTestsArguments,
    cabalTestCommands,
) where

import Data.Char (isSpace)
import Data.Kind (Type)
import Data.List (intercalate, unsnoc)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (UnitId (UnitId))
import Infector.Protocol.Session (requireModuleOption)

-- | What the invocation needs to know.
type CabalTestRequest :: Type
data CabalTestRequest = CabalTestRequest
    { requestBuildDirectory :: FilePath
    , requestPluginPackageDb :: FilePath
    -- ^ The package database that holds the plugin's package.
    , requestPluginUnitId :: UnitId
    , requestSessionFile :: FilePath
    -- ^ The session file, which the plugin takes as its one option.
    , requestTestWrapper :: FilePath
    -- ^ The program that cabal runs each test suite through.
    , requestExtraArguments :: [String]
    -- ^ The arguments that the user passed on with @--cabal-arg@, in their order.
    }
    deriving stock (Eq, Show)

{- | The arguments after the program name, in this order.
They're `test`, `all`, `--builddir=<build directory>`, and `--ghc-option=-package-db=<package database>`.
Then come `--ghc-option=-plugin-package-id=<unit id>`, `--ghc-option=-fplugin=Infector.Plugin`, and `--ghc-option=-fplugin-opt=Infector.Plugin:<session file>`.
`--ghc-option=-fplugin-trustworthy`, `--test-wrapper=<test wrapper>`, and `--test-show-details=direct` follow.
The extra arguments come last, in their order.
Each argument stays one element, whatever spaces or characters beyond ASCII its path holds, because no shell reads the vector.
-}
cabalTestArguments :: CabalTestRequest -> [String]
cabalTestArguments = snd . cabalTestCommands Nothing

-- | Finish local library registrations before Cabal prepares any test environment.
cabalBuildTestsArguments :: CabalTestRequest -> [String]
cabalBuildTestsArguments = fst . cabalTestCommands Nothing

-- | Use the same plugin and session for the build and capture invocations.
cabalTestCommands :: Maybe FilePath -> CabalTestRequest -> ([String], [String])
cabalTestCommands library request =
    ( ["build", "all:tests"] <> flags <> extra
    , ["test", "all"] <> flags <> ["--test-wrapper=" <> requestTestWrapper request, "--test-show-details=direct"] <> extra
    )
  where
    extra = requestExtraArguments request
    flags = ["--builddir=" <> requestBuildDirectory request] <> map ghcOption (["-package-db=" <> databaseArgument] <> loader <> ["-fplugin-trustworthy"])
    unit = unitIdString (requestPluginUnitId request)
    session = requestSessionFile request
    sessionOption = "-fplugin-opt=" <> pluginModule <> ":" <> session
    loader = case library of
        Nothing -> ["-plugin-package-id=" <> unit, "-fplugin=" <> pluginModule, sessionOption]
        Just path -> ["-fplugin-library=" <> intercalate ";" [path, unit, pluginModule, show [requireModuleOption, session]], sessionOption]
    -- GHC trims trailing whitespace from an attached option value.
    database = requestPluginPackageDb request
    databaseArgument = case unsnoc database of
        Just (_, final) | isSpace final -> database <> "/"
        _ -> database

    ghcOption :: String -> String
    ghcOption option = "--ghc-option=" <> option

    unitIdString :: UnitId -> String
    unitIdString (UnitId text) = Text.unpack text

-- | The module of the plugin package that defines the plugin.
pluginModule :: String
pluginModule = "Infector.Plugin"
