{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The command line of the developer command, read into a command or the usage failure that refuses it.
module Infector.Policy.Command (
    Command (..),
    UsageFailure (..),
    parseCommand,
    commandName,
    usageText,
    repositoryRootFiles,
    requireRepositoryRoot,
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text

-- | What the developer command does.
type Command :: Type
data Command
    = -- | Runs every gate over its default targets.
      Check
    | -- | Checks the package descriptions and the project's test suite inventory.
      CheckPackages
    | -- | Runs the gates that check single files over these files staged for a commit.
      Staged (NonEmpty FilePath)
    | -- | Rewrites the default targets of every gate whose defects a tool repairs.
      Format
    | -- | Runs the gate for commit messages over this message file, which git passes to the hook for commit messages.
      CommitMessage FilePath
    | -- | Builds what the fast suites need and runs each fast suite, keeping going after a failing suite.
      Test
    | -- | Builds what the slow suites need and runs each slow suite, keeping going after a failing suite.
      EndToEnd
    | -- | Matches the pinned dependencies with a local copy of the published advisories, outside @check@, since its verdict changes when an advisory appears.
      Advisories
    | -- | Builds both source archives and a validated bill of materials for each into this directory.
      ReleaseAssets FilePath
    deriving stock (Eq, Show)

-- | Why the developer command refuses to run, which it reports with the usage text and exit status 64.
type UsageFailure :: Type
data UsageFailure
    = -- | No argument names a command.
      MissingCommand
    | -- | The first argument names no command.
      UnknownCommand String
    | -- | A command that takes no arguments received these.
      UnexpectedArguments Command (NonEmpty String)
    | -- | The staged command received no file.
      MissingStagedFiles
    | -- | The command for commit messages received no file.
      MissingCommitMessageFile
    | -- | The command for release assets received no output directory.
      MissingAssetDirectory
    | -- | The current directory lacks these repository root files.
      MissingRootFiles (NonEmpty FilePath)
    deriving stock (Eq, Show)

-- | Reads the arguments that follow the program name.
parseCommand :: [String] -> Either UsageFailure Command
parseCommand [] = Left MissingCommand
parseCommand (word : arguments) = case word of
    "check" -> withNothingAfter Check arguments
    "check-packages" -> withNothingAfter CheckPackages arguments
    "format" -> withNothingAfter Format arguments
    "test" -> withNothingAfter Test arguments
    "e2e" -> withNothingAfter EndToEnd arguments
    "advisories" -> withNothingAfter Advisories arguments
    "staged" -> maybe (Left MissingStagedFiles) (Right . Staged) (nonEmpty arguments)
    "commit-message" -> case arguments of
        [] -> Left MissingCommitMessageFile
        file : rest -> withNothingAfter (CommitMessage file) rest
    "release-assets" -> case arguments of
        [] -> Left MissingAssetDirectory
        directory : rest -> withNothingAfter (ReleaseAssets directory) rest
    _ -> Left (UnknownCommand word)
  where
    withNothingAfter :: Command -> [String] -> Either UsageFailure Command
    withNothingAfter command rest = maybe (Right command) (Left . UnexpectedArguments command) (nonEmpty rest)

-- | The word that names a command on the command line.
commandName :: Command -> Text
commandName Check = "check"
commandName CheckPackages = "check-packages"
commandName (Staged _) = "staged"
commandName Format = "format"
commandName (CommitMessage _) = "commit-message"
commandName Test = "test"
commandName EndToEnd = "e2e"
commandName Advisories = "advisories"
commandName (ReleaseAssets _) = "release-assets"

-- | The synopsis of every command, printed to standard error with a usage failure.
usageText :: Text
usageText =
    Text.unlines
        [ "usage: repository-gates COMMAND"
        , ""
        , "Run from the repository root."
        , ""
        , "commands:"
        , "  check           run every gate over its default targets"
        , "  check-packages  check component dependencies and test suite membership"
        , "  staged FILE...  run the gates that check single files over these files staged for a commit"
        , "  format          rewrite the default targets of every gate whose defects a tool repairs"
        , "  commit-message FILE"
        , "                  check the commit message in FILE, which git passes to the hook for commit messages"
        , "  test            build the fast suites and run each of them, also after a failing one"
        , "  e2e             build the slow suites and run each of them, also after a failing one"
        , "  advisories      match the pinned dependencies with a local copy of the published advisories"
        , "  release-assets DIRECTORY"
        , "                  build both source archives and a validated bill of materials for each into DIRECTORY"
        ]

-- | The files whose presence identifies the current directory as the repository root.
repositoryRootFiles :: [FilePath]
repositoryRootFiles = ["cabal.project", "policy/infector-policy.cabal"]

-- | Refuses a command outside the repository root, given the root files that the current directory lacks.
requireRepositoryRoot :: [FilePath] -> Command -> Either UsageFailure Command
requireRepositoryRoot missing command = maybe (Right command) (Left . MissingRootFiles) (nonEmpty missing)
