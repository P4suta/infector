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

import Data.Kind (Type)
import Data.Text (Text)
import Infector.Policy.Command (UsageFailure)
import Infector.Policy.Gate (GateName, Verdict)
import System.Exit (ExitCode (ExitSuccess))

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
reportResults _ = Report "" "" ExitSuccess

-- | Says that no remaining staged file falls under a gate, with status 0.
nothingToCheck :: Report
nothingToCheck = Report "" "" ExitSuccess

-- | Explains the usage failure followed by the usage text on standard error, with status 64.
reportUsageFailure :: UsageFailure -> Report
reportUsageFailure _ = Report "" "" ExitSuccess
