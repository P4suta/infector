{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The command line of @infector@: its one command @run@, the options of that command, and the usage errors.
Scopes and report formats other than JSON are later work.
-}
module Infector.Core.CommandLine (
    Command (..),
    RunOptions (..),
    ReportRequest (..),
    parseCommandLine,
    UsageError (..),
    renderUsageError,
    usageText,
) where

import Data.Kind (Type)
import Data.Text (Text)
import Infector.Core.BuildPlan (UnitId)

-- | What the command line asks @infector@ to do.
type Command :: Type
newtype Command
    = -- | Run a campaign on the project in the working directory.
      RunCommand RunOptions
    deriving stock (Eq, Show)

-- | The options of @run@.
type RunOptions :: Type
data RunOptions = RunOptions
    { optionPluginPackageDb :: FilePath
    -- ^ The package database that holds the plugin's package, from @--plugin-package-db@.
    , optionPluginUnitId :: UnitId
    -- ^ The unit id of the plugin's package, from @--plugin-unit-id@.
    , optionReports :: [ReportRequest]
    -- ^ The reports to write, from each @--report@ in their order.
    }
    deriving stock (Eq, Show)

-- | A report that @run@ writes.
type ReportRequest :: Type
newtype ReportRequest
    = -- | The native report in JSON at this path, from @--report json=PATH@.
      JsonReport FilePath
    deriving stock (Eq, Show)

{- | The command of these arguments, or the usage error.

The first argument names the command, whatever it looks like, and the one command is @run@.
Each later argument is an option, which starts with @--@.
An option takes its value after @=@ in the same argument, or else as the next argument, whatever that argument looks like.
@--plugin-package-db@ and @--plugin-unit-id@ must each appear exactly once.
@--report@ may appear any number of times, and its value is a format, @=@, and a path, where the one format is @json@.
An empty value fails with 'EmptyValue' before any other rule for that value, and an unknown option fails with 'UnknownOption' whether a value follows it or not.
A value of @--report@ without @=@ fails with 'ReportWithoutPath', and an empty path fails with 'EmptyValue'.
Apart from those two orders, when more than one error applies, the parser names one of them, and which one stays unspecified.
-}
parseCommandLine :: [String] -> Either UsageError Command
parseCommandLine _ = Left (UnknownCommand "stub")

-- | Why arguments aren't a command line of @infector@, where every error but 'NoCommand' names the offending argument or option.
type UsageError :: Type
data UsageError
    = -- | No argument names a command.
      NoCommand
    | -- | The first argument names no command of @infector@.
      UnknownCommand String
    | -- | This argument looks like an option, but @run@ has no such option.
      UnknownOption String
    | -- | This option is the last argument and has no value.
      MissingValue String
    | -- | This option has the empty value.
      EmptyValue String
    | -- | This required option doesn't appear.
      MissingOption String
    | -- | This option appears more than once, but it takes one value.
      RepeatedOption String
    | -- | This value of @--report@ names a format other than @json@.
      UnknownReportFormat String
    | -- | This value of @--report@ holds no @=@, so it names no path.
      ReportWithoutPath String
    | -- | This argument after the command isn't an option.
      UnexpectedArgument String
    deriving stock (Eq, Show)

{- | The usage error as one line that starts with @infector: @, names the error, and then names the offending argument after a colon.
An argument that holds a character of Unicode's general categories Cc, Cf, Zl, Zp, Cs, Co, or Cn stays out, so the line never breaks or reorders.
-}
renderUsageError :: UsageError -> Text
renderUsageError _ = "stub"

-- | The usage of @infector@, which names the command and each of its options.
usageText :: Text
usageText = "stub"
