{-# LANGUAGE OverloadedStrings #-}

-- | Gate definitions, verdicts, and the pure decisions around running a gate's tools.
module Infector.Policy.Gate (
    Gate (..),
    GateName (..),
    Target (..),
    Environment (..),
    Executable (..),
    Invocation (..),
    Discovery (..),
    Output (..),
    Outcome (..),
    Diagnostic (..),
    Rejection (..),
    Verdict (..),
    plan,
    judge,
) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import System.Exit (ExitCode)

-- | The stable name of a gate, which also names its fixture directory.
newtype GateName = GateName {gateNameText :: Text}
    deriving (Eq, Show)

-- | A file or directory that a gate inspects, relative to the repository root unless absolute.
newtype Target = Target {targetPath :: FilePath}
    deriving (Eq, Show)

-- | The name of an executable that a gate runs.
newtype Executable = Executable {executableName :: FilePath}
    deriving (Eq, Show)

-- | The host facts that a gate run depends on.
data Environment = Environment
    { repositoryRoot :: FilePath
    -- ^ The absolute path of the repository whose configuration the gates apply.
    , toolSearchPath :: [FilePath]
    -- ^ The directories searched in order for a gate's executable.
    }
    deriving (Eq, Show)

-- | A command line and the directory it runs in.
data Invocation = Invocation
    { invocationExecutable :: Executable
    , invocationArguments :: [String]
    , invocationDirectory :: FilePath
    }
    deriving (Eq, Show)

-- | What the adapter found at one target.
data Discovery
    = -- | The target does not exist.
      Absent Target
    | -- | The target exists and holds these files, including itself when it is a file.
      Present Target [FilePath]
    deriving (Eq, Show)

-- | The captured streams of a finished tool.
data Output = Output
    { standardOutput :: Text
    , standardError :: Text
    }
    deriving (Eq, Show)

-- | What happened when the adapter ran an invocation.
data Outcome
    = -- | The executable is not on the tool search path.
      Unavailable Executable
    | -- | The tool ran and exited.
      Completed ExitCode Output
    deriving (Eq, Show)

-- | A tool's report, kept verbatim.
newtype Diagnostic = Diagnostic {diagnosticText :: Text}
    deriving (Eq, Show)

-- | Why a gate refused its targets.
data Rejection
    = -- | The tool reported defects.
      Findings Diagnostic
    | -- | No target holds an input that the gate covers.
      EmptyCoverage
    | -- | A target does not exist.
      MissingTarget Target
    | -- | The gate's executable is not on the tool search path.
      MissingTool Executable
    deriving (Eq, Show)

-- | The result of running a gate.
data Verdict
    = Accepted
    | Rejected Rejection
    deriving (Eq, Show)

-- | A gate with its default targets in this repository, the inputs it covers, and what it runs.
data Gate = Gate
    { gateName :: GateName
    , gateDefaultTargets :: [Target]
    , gateCovers :: FilePath -> Bool
    -- ^ Selects the discovered files that the gate checks.
    , gateInvocations :: Environment -> NonEmpty FilePath -> NonEmpty Invocation
    -- ^ Builds the command lines that check the covered files.
    }

-- | Decides what to run for the discovered targets, or why to refuse before running anything.
plan :: Environment -> Gate -> [Discovery] -> Either Rejection (NonEmpty Invocation)
plan _ _ _ = Left EmptyCoverage

-- | Interprets a finished invocation.
judge :: Outcome -> Verdict
judge _ = Rejected (Findings (Diagnostic "infector-policy: judge is a stub"))
