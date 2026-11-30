{-# LANGUAGE OverloadedStrings #-}

-- | The repository's gates, each defined once for the developer command and the policy tests.
module Infector.Policy.Gates (
    gates,
    formatHaskell,
    formatCabal,
    lint,
    corePurity,
    warnings,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Infector.Policy.Gate (
    Attribution (CheckedFile, ToolNamesFiles),
    Environment (repositoryRoot),
    Executable (Executable),
    Gate (Gate, gateCovers, gateDefaultTargets, gateInvocations, gateName),
    GateName (GateName),
    Invocation (Invocation),
    Target (Target),
 )
import System.FilePath (takeExtension, (</>))

-- | Every gate, in the order the developer command runs them.
gates :: [Gate]
gates = [formatHaskell, formatCabal, lint, corePurity, warnings]

-- | Fourmolu in check mode over Haskell sources.
formatHaskell :: Gate
formatHaskell =
    Gate
        { gateName = GateName "format-haskell"
        , gateDefaultTargets = haskellSources
        , gateCovers = const isHaskellSource
        , gateInvocations = \environment sources ->
            Invocation
                (Executable "fourmolu")
                (["--mode", "check", "--config", repositoryRoot environment </> "fourmolu.yaml", "--"] <> toList sources)
                (repositoryRoot environment)
                ToolNamesFiles
                :| []
        }

-- | cabal-gild in check mode over package descriptions, one file per run because its report names no file.
formatCabal :: Gate
formatCabal =
    Gate
        { gateName = GateName "format-cabal"
        , gateDefaultTargets = [Target "policy/infector-policy.cabal"]
        , gateCovers = const (\path -> takeExtension path == ".cabal")
        , gateInvocations = \environment descriptions ->
            fmap
                ( \description ->
                    Invocation
                        (Executable "cabal-gild")
                        ["--mode=check", "--", description]
                        (repositoryRoot environment)
                        (CheckedFile description)
                )
                descriptions
        }

-- | HLint with the repository configuration over Haskell sources.
lint :: Gate
lint =
    Gate
        { gateName = GateName "lint"
        , gateDefaultTargets = haskellSources
        , gateCovers = const isHaskellSource
        , gateInvocations = \environment sources ->
            Invocation
                (Executable "hlint")
                (["--hint=" <> repositoryRoot environment </> ".hlint.yaml", "--"] <> toList sources)
                (repositoryRoot environment)
                ToolNamesFiles
                :| []
        }

-- | Refuses effect imports in modules whose names start with @Infector.Core.@.
corePurity :: Gate
corePurity = stub "core-purity" "hlint" haskellSources

-- | Builds each target project with cabal, whose warning configuration decides which diagnostics fail the build.
warnings :: Gate
warnings = stub "warnings" "cabal" [Target "."]

haskellSources :: [Target]
haskellSources = [Target "policy/src", Target "policy/test"]

isHaskellSource :: FilePath -> Bool
isHaskellSource path = takeExtension path == ".hs"

stub :: Text -> FilePath -> [Target] -> Gate
stub name executable targets =
    Gate
        { gateName = GateName name
        , gateDefaultTargets = targets
        , gateCovers = const (const False)
        , gateInvocations = \environment _ ->
            Invocation (Executable executable) [] (repositoryRoot environment) ToolNamesFiles :| []
        }
