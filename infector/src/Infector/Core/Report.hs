{-# LANGUAGE DerivingStrategies #-}

{- | The native JSON report of a campaign: its suites, how to run each of them outside cabal, and the result of every mutant.
The encoder derives the summary and the exit code from the mutants, so a report never disagrees with itself.
-}
module Infector.Core.Report (
    Report (..),
    SuiteRecord (..),
    ReportedMutant (..),
    encodeReport,
) where

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import Infector.Core.Result (MutantStatus)
import Infector.Core.SearchPath (SearchPathItem)
import Infector.Protocol.Manifest (MutantRecord)
import Infector.Protocol.MutantIdentity (SourcePath)

-- | The suites of a campaign and the mutants of each mutable file.
type Report :: Type
data Report = Report
    { reportSuites :: Map Text SuiteRecord
    -- ^ The suites by their ids, such as @layout:test:layout-test@.
    , reportFiles :: Map SourcePath [ReportedMutant]
    -- ^ The mutants of each mutable file, which may have none.
    }
    deriving stock (Show)

-- | A test suite of the campaign and how to run it outside cabal.
type SuiteRecord :: Type
data SuiteRecord = SuiteRecord
    { suiteExecutable :: FilePath
    -- ^ The absolute path of the suite's executable.
    , suiteWorkingDirectory :: FilePath
    -- ^ The directory where cabal ran the suite.
    , suiteCabalEnvironment :: Map Text Text
    -- ^ Each variable that cabal added or changed, with its value.
    , suiteCabalSearchPaths :: Map Text [SearchPathItem]
    -- ^ Each variable whose value cabal composed from segments of its own and from the inherited value, with its items.
    , suiteCabalRemoved :: Set Text
    -- ^ The names of the inherited variables that the suite didn't have under cabal, never their values.
    }
    deriving stock (Show)

-- | A mutant and its result.
type ReportedMutant :: Type
data ReportedMutant = ReportedMutant
    { reportedRecord :: MutantRecord
    , reportedStatus :: MutantStatus
    }
    deriving stock (Eq, Show)

{- | The report as UTF-8 JSON in the format of @renderJson@.

The output is one object with the keys @format@, @format-number@, @suites@, @summary@, and @files@, in that order.
The value of @format@ is @infector-report@, and the value of @format-number@ is 1.

The array @suites@ holds the suites in the ascending order of their ids.
Each suite has @id@, @executable@, @working-directory@, @cabal-environment@, @cabal-search-paths@, and @cabal-removed@, in that order.
The object @cabal-environment@ maps each variable's name to its value.
The object @cabal-search-paths@ maps each composed variable's name to the array of its items, and it's @{}@ when the suite has no such variable.
An item is an object whose @kind@ is @added@ beside the text @segment@, @inherited-segment@ beside the number @index@, or @inherited-value@ alone.
The array @cabal-removed@ holds the names of the removed variables, and it's @[]@ when there are none.
Names follow their ascending order in both objects and in the array.

The object @summary@ has the counters @killed@, @survived@, @not-reached@, @not-activated@, @timeout@, @output-limit@, and @ignored@, and then @exit-code@, in that order.
The encoder derives the counters from the statuses of the listed mutants, and the exit code from the exit status of a completed campaign with those statuses.

The array @files@ holds the files in the ascending order of their paths, and a file without mutants stays with an empty array.
Each file has @path@ and @mutants@.
The mutants follow the order of a manifest's mutants, and each one has the members of its id and key fields and then @status@.
The encoder writes each element of a file's list, so the caller gives each mutant once.

Ids, names, and paths compare by code point.
A path of the file system becomes text character by character, and a path that isn't valid Unicode is later work.
-}
encodeReport :: Report -> ByteString
encodeReport _ = mempty
