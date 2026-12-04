{-# LANGUAGE DerivingStrategies #-}

{- | The arguments of the one @cabal@ invocation that builds the instrumented tree and captures the environment of each test suite.
The compiler flags of the plugin are the only footprint in the user's build, each passed as its own @--ghc-option@.
-}
module Infector.Core.CabalInvocation (
    CabalTestRequest (..),
    cabalTestArguments,
    cabalBuildTestsArguments,
) where

import Data.Char (isSpace)
import Data.Kind (Type)
import Data.List (unsnoc)
import Data.Text qualified as Text
import Infector.Core.BuildPlan (UnitId (UnitId))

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
cabalTestArguments request =
    ["test", "all"]
        <> instrumentationFlags request
        <> ["--test-wrapper=" <> requestTestWrapper request, "--test-show-details=direct"]
        <> requestExtraArguments request

-- | Finish local library registrations before Cabal prepares any test environment.
cabalBuildTestsArguments :: CabalTestRequest -> [String]
cabalBuildTestsArguments request = ["build", "all:tests"] <> instrumentationFlags request <> requestExtraArguments request

instrumentationFlags :: CabalTestRequest -> [String]
instrumentationFlags request =
    [ "--builddir=" <> requestBuildDirectory request
    , ghcOption ("-package-db=" <> databaseArgument)
    , ghcOption ("-plugin-package-id=" <> unitIdString (requestPluginUnitId request))
    , ghcOption ("-fplugin=" <> pluginModule)
    , ghcOption ("-fplugin-opt=" <> pluginModule <> ":" <> requestSessionFile request)
    , ghcOption "-fplugin-trustworthy"
    ]
  where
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
