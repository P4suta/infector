{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Gate definitions, verdicts, and the pure decisions around running a gate's tools.
module Infector.Policy.Gate (
    Gate (..),
    GateName (..),
    Scope (..),
    Target (..),
    holds,
    Environment (..),
    Executable (..),
    Invocation (..),
    Check (..),
    ProjectPackage (..),
    ProjectFiles (..),
    ProjectPackages (..),
    Attribution (..),
    Discovery (..),
    Output (..),
    Outcome (..),
    Diagnostic (..),
    Rejection (..),
    Verdict (..),
    plan,
    toolEnvironment,
    judge,
    assess,
    assessOutput,
    decide,
    conclude,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List (intercalate, isPrefixOf)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (normalise, searchPathSeparator, splitDirectories)

-- | The stable name of a gate, which also names its fixture directory.
type GateName :: Type
newtype GateName = GateName {gateNameText :: Text}
    deriving stock (Eq, Show)

-- | A file or directory that a gate inspects, relative to the repository root unless absolute.
type Target :: Type
newtype Target = Target {targetPath :: FilePath}
    deriving stock (Eq, Show)

-- | Whether a path lies at or below a target, compared by whole path components, so that the target @.@ holds every relative path.
holds :: Target -> FilePath -> Bool
holds target path = components (targetPath target) `isPrefixOf` components path
  where
    components :: FilePath -> [FilePath]
    components = filter (/= ".") . splitDirectories . normalise

-- | What a gate's verdict depends on.
type Scope :: Type
data Scope
    = -- | Only the files the gate receives, so the gate can check any part of its default targets alone, such as the files staged for a commit.
      ReceivedFiles
    | -- | Every file of the Cabal project that the gate builds, so no part of the project's files decides the verdict alone.
      WholeProject
    deriving stock (Eq, Show)

-- | The name of an executable that a gate runs.
type Executable :: Type
newtype Executable = Executable {executableName :: FilePath}
    deriving stock (Eq, Show)

-- | The host facts that a gate run depends on.
type Environment :: Type
data Environment = Environment
    { repositoryRoot :: FilePath
    -- ^ The absolute path of the repository whose configuration the gates apply.
    , toolSearchPath :: [FilePath]
    -- ^ The directories searched in order for a gate's executable.
    }
    deriving stock (Eq, Show)

-- | A command line, the directory it runs in, and how its findings name the offending file.
type Invocation :: Type
data Invocation = Invocation
    { invocationExecutable :: Executable
    , invocationArguments :: [String]
    , invocationDirectory :: FilePath
    , invocationAttribution :: Attribution
    }
    deriving stock (Eq, Show)

-- | One step of a gate's run.
type Check :: Type
data Check
    = -- | Runs a tool.
      RunTool Invocation
    | {- | Runs a tool, and decides about the output of a run that exits with status 0 in the developer command itself.
      The decision gives the diagnostic of a refused output or nothing, since a tool can print a defect and still exit with status 0.
      -}
      RunToolAndDecide Invocation (Output -> Maybe Diagnostic)
    | {- | Reads the file at this path, relative to the repository root unless absolute, and decides about its bytes in the developer command itself.
      The decision gives the diagnostic of a refused file, which the gate's findings name with the file's path, or nothing for an accepted file.
      -}
      DecideFile FilePath (ByteString -> Maybe Diagnostic)
    | {- | Reads the project file at this path, relative to the repository root unless absolute, and decides about the project in the developer command itself.
      The first function gives the local files that a project file's bytes import, each relative to the repository root unless absolute.
      The adapter reads every local file that the project file imports, directly or through another import, each once by its canonical path.
      A cycle of imports thus ends, also one through a parent directory or a link.
      The second decision takes the project file and those imported files, and it gives the package directories or the diagnostic of a project that it can't read.
      Each directory lies relative to the project file's directory.
      The adapter then reads the package descriptions, the files with the extension @.cabal@, directly in each such directory, and a directory that doesn't exist holds none.
      The adapter also lists every package description below the project file's directory, without following a linked directory.
      The third decision gives the diagnostic of a refused project or nothing, and the gate's findings name the project file.
      -}
      DecideProject FilePath (FilePath -> ByteString -> [FilePath]) (ProjectFiles -> Either Diagnostic [FilePath]) (ProjectPackages -> Maybe Diagnostic)

{- | The packages that a project file names, and every package description that the project's directory holds.
Every path is relative to the repository root unless absolute.
-}
type ProjectPackages :: Type
data ProjectPackages = ProjectPackages
    { packagesDirectory :: FilePath
    -- ^ The directory of the project file.
    , namedPackages :: [ProjectPackage]
    -- ^ Each package directory that the project file names, in its order, with the descriptions directly in it.
    , heldDescriptions :: [FilePath]
    -- ^ Every file with the extension @.cabal@ at any depth below the directory of the project file, in ascending order.
    }
    deriving stock (Eq, Show)

{- | A project file with every local file that it imports directly or through another import.
Each path is relative to the repository root unless absolute.
-}
type ProjectFiles :: Type
data ProjectFiles = ProjectFiles
    { projectFile :: (FilePath, ByteString)
    -- ^ The project file and its bytes.
    , importedFiles :: [(FilePath, Maybe ByteString)]
    -- ^ Each imported file once, in the order in which the imports first name it, with its bytes or nothing for a file that doesn't exist.
    }
    deriving stock (Eq, Show)

{- | One package directory that a project file names, with each package description directly in it.
The directory and each description's path are relative to the repository root unless absolute, and the descriptions come in ascending order of their paths.
-}
type ProjectPackage :: Type
data ProjectPackage = ProjectPackage
    { projectPackageDirectory :: FilePath
    , projectPackageDescriptions :: [(FilePath, ByteString)]
    }
    deriving stock (Eq, Show)

-- | How the findings of a failing invocation name the offending file.
type Attribution :: Type
data Attribution
    = -- | The tool's report names every offending file.
      ToolNamesFiles
    | -- | The invocation checks this one file, and the tool's report leaves its path out.
      CheckedFile FilePath
    deriving stock (Eq, Show)

-- | What the adapter found at one target.
type Discovery :: Type
data Discovery
    = -- | The target does not exist.
      Absent Target
    | -- | The target exists and holds these files, each joined to the target's path, including the target itself when it is a file.
      Present Target [FilePath]
    deriving stock (Eq, Show)

-- | The captured streams of a finished tool.
type Output :: Type
data Output = Output
    { standardOutput :: Text
    , standardError :: Text
    }
    deriving stock (Eq, Show)

-- | What happened when the adapter ran an invocation.
type Outcome :: Type
data Outcome
    = -- | The executable is not on the tool search path.
      Unavailable Executable
    | -- | The tool ran and exited.
      Completed ExitCode Output
    deriving stock (Eq, Show)

-- | The output of each failing tool, kept verbatim and prefixed with the checked file when the tool leaves the path out.
type Diagnostic :: Type
newtype Diagnostic = Diagnostic {diagnosticText :: Text}
    deriving stock (Eq, Show)

-- | Why a gate refused its targets.
type Rejection :: Type
data Rejection
    = -- | The tool reported defects.
      Findings Diagnostic
    | -- | No target holds an input that the gate covers.
      EmptyCoverage
    | -- | A target does not exist.
      MissingTarget Target
    | -- | The gate's executable is not on the tool search path.
      MissingTool Executable
    deriving stock (Eq, Show)

-- | The result of running a gate.
type Verdict :: Type
data Verdict
    = Accepted
    | Rejected Rejection
    deriving stock (Eq, Show)

-- | A gate with its default targets in this repository, the inputs it covers, and what it runs.
type Gate :: Type
data Gate = Gate
    { gateName :: GateName
    , gateDefaultTargets :: [Target]
    , gateScope :: Scope
    , gateCovers :: Target -> FilePath -> Bool
    -- ^ Selects the files discovered in a target that the gate checks.
    , gateChecks :: Environment -> NonEmpty FilePath -> [Check]
    -- ^ Builds the checks of the covered files, none when no covered file falls under the gate's rule.
    , gateRepairInvocations :: Maybe (Environment -> NonEmpty FilePath -> [Invocation])
    -- ^ Builds the command lines that rewrite the covered files so that the gate accepts them, for a gate whose defects a tool repairs.
    }

-- | Decides what to run for the discovered targets, or why to refuse before running anything.
plan :: Environment -> Gate -> [Discovery] -> Either Rejection [Check]
plan environment gate discoveries = do
    present <- traverse existing discoveries
    case nonEmpty [file | (target, files) <- present, file <- files, gateCovers gate target file] of
        Nothing -> Left EmptyCoverage
        Just covered -> Right (gateChecks gate environment covered)
  where
    existing :: Discovery -> Either Rejection (Target, [FilePath])
    existing (Absent target) = Left (MissingTarget target)
    existing (Present target files) = Right (target, files)

-- | The variables a tool runs with: the inherited ones, with the search path replaced by the tool search path.
toolEnvironment :: Environment -> [(String, String)] -> [(String, String)]
toolEnvironment environment inherited =
    ("PATH", intercalate [searchPathSeparator] (toolSearchPath environment))
        : filter ((/= "PATH") . fst) inherited

-- | Interprets a finished invocation.
judge :: Outcome -> Verdict
judge (Unavailable executable) = Rejected (MissingTool executable)
judge (Completed ExitSuccess _) = Accepted
judge (Completed (ExitFailure _) (Output output errors)) = Rejected (Findings (Diagnostic (appendLines output errors)))

-- | Interprets a finished invocation and names the checked file in findings whose report leaves it out.
assess :: Invocation -> Outcome -> Verdict
assess invocation outcome = attribute (invocationAttribution invocation) (judge outcome)

{- | Interprets a finished invocation as 'assess' does, and refuses the output of a run that exited with status 0 when the decision gives a diagnostic.
The findings of such a refusal are the decision's diagnostic, which names the files itself.
-}
assessOutput :: Invocation -> (Output -> Maybe Diagnostic) -> Outcome -> Verdict
assessOutput invocation decision outcome = case outcome of
    Completed ExitSuccess output -> maybe Accepted (Rejected . Findings) (decision output)
    _ -> assess invocation outcome

-- | Interprets the decision about a file's bytes and names the file in the findings of a refused one.
decide :: FilePath -> (ByteString -> Maybe Diagnostic) -> ByteString -> Verdict
decide path decision bytes = maybe Accepted (attribute (CheckedFile path) . Rejected . Findings) (decision bytes)

-- | Combines the verdicts of every check of a gate in order and keeps the findings of each.
conclude :: [Verdict] -> Verdict
conclude = foldr combine Accepted

-- | Names the checked file in findings whose report leaves it out.
attribute :: Attribution -> Verdict -> Verdict
attribute (CheckedFile path) (Rejected (Findings diagnostic)) =
    Rejected (Findings (Diagnostic (Text.pack path <> ": " <> diagnosticText diagnostic)))
attribute _ verdict = verdict

{- | Combines two verdicts in order.
A refusal other than findings means the gate could not check everything, so it outweighs findings.
-}
combine :: Verdict -> Verdict -> Verdict
combine Accepted later = later
combine earlier Accepted = earlier
combine (Rejected (Findings earlier)) (Rejected (Findings later)) =
    Rejected (Findings (Diagnostic (appendLines (diagnosticText earlier) (diagnosticText later))))
combine (Rejected (Findings _)) incomplete = incomplete
combine incomplete _ = incomplete

-- | Joins two reports so that the last line of the first stays a line of its own.
appendLines :: Text -> Text -> Text
appendLines first second
    | Text.null first || "\n" `Text.isSuffixOf` first = first <> second
    | otherwise = first <> "\n" <> second
