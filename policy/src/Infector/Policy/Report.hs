{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The text and exit status that the developer command reports.
module Infector.Policy.Report (
    GateResult (..),
    Report (..),
    reportResults,
    nothingToCheck,
    reportUsageFailure,
) where

import Data.Foldable (toList)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Policy.Command (
    UsageFailure (MissingAssetDirectory, MissingCommand, MissingCommitMessageFile, MissingRootFiles, MissingStagedFiles, UnexpectedArguments, UnknownCommand),
    commandName,
    usageText,
 )
import Infector.Policy.Gate (
    Diagnostic (diagnosticText),
    Executable (executableName),
    GateName (gateNameText),
    Rejection (EmptyCoverage, Findings, MissingTarget, MissingTool),
    Target (targetPath),
    Verdict (Accepted, Rejected),
 )
import System.Exit (ExitCode (ExitFailure, ExitSuccess))

-- | What became of one gate in a run of the developer command.
type GateResult :: Type
data GateResult
    = -- | The gate ran and reached this verdict.
      Ran GateName Verdict
    | -- | The gate did not run, because no staged file falls under it.
      Skipped GateName
    deriving stock (Eq, Show)

-- | What the developer command prints on each stream and the status it exits with.
type Report :: Type
data Report = Report
    { reportStandardOutput :: Text
    , reportStandardError :: Text
    , reportExitCode :: ExitCode
    }
    deriving stock (Eq, Show)

{- | One line for each gate in order, with its name and verdict and the reason for each refusal, followed by the indented diagnostic of each tool that reported defects.
The status is 1 when a gate rejected its files and 0 otherwise.
-}
reportResults :: [GateResult] -> Report
reportResults results = Report (foldMap describe results) "" (if any isRejection results then ExitFailure 1 else ExitSuccess)
  where
    isRejection :: GateResult -> Bool
    isRejection (Ran _ (Rejected _)) = True
    isRejection _ = False

-- | The line of one gate and the indented diagnostic below it.
describe :: GateResult -> Text
describe (Skipped name) = gateLine name "skipped, no covered file"
describe (Ran name Accepted) = gateLine name "accepted"
describe (Ran name (Rejected rejection)) = case rejection of
    Findings diagnostic -> gateLine name "rejected" <> indent (diagnosticText diagnostic)
    EmptyCoverage -> gateLine name "rejected, no covered file"
    MissingTarget target -> gateLine name ("rejected, missing target " <> Text.pack (targetPath target))
    MissingTool executable -> gateLine name ("rejected, missing tool " <> Text.pack (executableName executable))

gateLine :: GateName -> Text -> Text
gateLine name outcome = gateNameText name <> ": " <> outcome <> "\n"

-- | Indents every nonblank line by two spaces and ends every line with a line break.
indent :: Text -> Text
indent = Text.unlines . map (\line -> if Text.null line then line else "  " <> line) . Text.lines

-- | Says that no remaining staged file falls under a gate, with status 0.
nothingToCheck :: Report
nothingToCheck = Report "nothing to check, because no staged file falls under a gate\n" "" ExitSuccess

-- | Explains the usage failure followed by the usage text on standard error, with status 64.
reportUsageFailure :: UsageFailure -> Report
reportUsageFailure failure = Report "" ("repository-gates: " <> explain failure <> "\n\n" <> usageText) (ExitFailure 64)
  where
    explain :: UsageFailure -> Text
    explain MissingCommand = "no command given"
    explain (UnknownCommand word) = "unknown command \"" <> Text.pack word <> "\""
    explain (UnexpectedArguments command arguments) =
        commandName command <> " takes no arguments, but received " <> Text.unwords (map Text.pack (toList arguments))
    explain MissingStagedFiles = "staged needs at least one file"
    explain MissingCommitMessageFile = "commit-message needs the path of one commit message file"
    explain MissingAssetDirectory = "release-assets needs the path of one output directory"
    explain (MissingRootFiles files) =
        "the current directory is not the repository root, because it lacks " <> Text.intercalate ", " (map Text.pack (toList files))
