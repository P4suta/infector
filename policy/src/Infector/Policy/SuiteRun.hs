{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The pure halves of the commands that run a list of test suites: the cabal command lines of a run, and the report of how it ended.
The adapter runs the command lines and gives the endings back.
-}
module Infector.Policy.SuiteRun (
    SuitePlan (..),
    suitePlan,
    BuildEnding (..),
    SuiteRun (..),
    suiteRunReport,
) where

import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Policy.Report (Report (Report))
import Infector.Policy.Suites (SuiteTarget, renderSuiteTarget)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))

-- | The arguments of cabal's command lines in a run of a list of suites.
type SuitePlan :: Type
data SuitePlan = SuitePlan
    { planBuild :: [String]
    -- ^ The arguments of the one build that comes first.
    , planTests :: [(SuiteTarget, [String])]
    -- ^ Each suite in the order of the list, with the arguments of its own test invocation.
    }
    deriving stock (Eq, Show)

{- | The command lines of a run of these suites.
The build names every listed target, so it builds every library that any listed suite needs before a suite runs.
Each suite then runs in an invocation of its own, so no suite runs while cabal still builds a library of its package.
A test invocation of more than one target after no build ran a suite before cabal had registered its package's library, and cabal failed with Cabal-9341.
-}
suitePlan :: [SuiteTarget] -> SuitePlan
suitePlan targets = SuitePlan ("build" : map cabalTarget targets) [(target, ["test", cabalTarget target]) | target <- targets]
  where
    cabalTarget :: SuiteTarget -> String
    cabalTarget = Text.unpack . renderSuiteTarget

-- | How the build of a run ended.
type BuildEnding :: Type
data BuildEnding
    = -- | The tool search path holds no @cabal@, so nothing ran.
      BuildWithoutCabal
    | -- | The build ran and exited with this status, a negative one for the signal that ended it.
      BuildEnded ExitCode
    deriving stock (Eq, Show)

-- | How a run of a list of suites ended.
type SuiteRun :: Type
data SuiteRun = SuiteRun
    { runBuild :: BuildEnding
    , runSuites :: [(SuiteTarget, Maybe ExitCode)]
    -- ^ Each listed suite in order, with the status of its test invocation, or nothing for a suite that didn't run.
    }
    deriving stock (Eq, Show)

{- | The report of a run: a line for the build, then a line for each suite in order, each naming the result.

The build line is @build: passed@, @build: failed with status N@, @build: ended by signal N@, or @build: not run, missing tool cabal@.
A suite's line starts with its target as Cabal names it, followed by @: passed@, @: failed with status N@, or @: ended by signal N@.
A suite that didn't run gets @: not run, because the build failed@ after a failed build and @: not run, because cabal is missing@ without cabal.
After a passed build, a suite without a status gets @: not run@.
An empty list of suites gives the line @no suite listed@ after the build line.
The status is 0 when the build passed and every suite of a nonempty list passed, and 1 otherwise.
The report goes to standard output alone, since cabal's own output goes to standard error.
-}
suiteRunReport :: SuiteRun -> Report
suiteRunReport (SuiteRun build suites) = Report (Text.unlines (("build: " <> buildResult) : suiteLines)) "" status
  where
    buildResult :: Text
    buildResult = case build of
        BuildWithoutCabal -> "not run, missing tool cabal"
        BuildEnded code -> ending code

    suiteLines :: [Text]
    suiteLines = case suites of
        [] -> ["no suite listed"]
        _ -> [renderSuiteTarget target <> ": " <> maybe notRun ending result | (target, result) <- suites]

    -- Why a suite without a status didn't run, as the build's ending says.
    notRun :: Text
    notRun = case build of
        BuildWithoutCabal -> "not run, because cabal is missing"
        BuildEnded ExitSuccess -> "not run"
        BuildEnded (ExitFailure _) -> "not run, because the build failed"

    ending :: ExitCode -> Text
    ending code = case code of
        ExitSuccess -> "passed"
        ExitFailure number
            | number < 0 -> "ended by signal " <> Text.pack (show (negate number))
            | otherwise -> "failed with status " <> Text.pack (show number)

    status :: ExitCode
    status
        | build == BuildEnded ExitSuccess && not (null suites) && all ((== Just ExitSuccess) . snd) suites = ExitSuccess
        | otherwise = ExitFailure 1
