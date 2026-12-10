-- | The developer command, which gathers the host facts, runs the gates that its command line selects, and prints the report.
module Main (main) where

import Control.Monad (filterM)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text.Encoding (encodeUtf8)
import Infector.Policy.Command (Command (Advisories, Check, CheckPackages, CommitMessage, EndToEnd, Format, ReleaseAssets, Staged, Test), parseCommand, repositoryRootFiles, requireRepositoryRoot)
import Infector.Policy.Gate (Environment (Environment), Gate (gateDefaultTargets, gateName), Target (Target))
import Infector.Policy.Gates (commitMessage, gates, packageGates, repairs)
import Infector.Policy.Report (GateResult (Ran, Skipped), Report (Report), nothingToCheck, reportResults, reportUsageFailure)
import Infector.Policy.Run (discover, runAdvisoryCommand, runGate, runReleaseAssetsCommand, runSuites)
import Infector.Policy.Staged (StagedCheck (CheckCovered, SkipUncovered), StagedPlan (NothingToCheck, StagedChecks), planStaged)
import Infector.Policy.SuiteRun (suiteRunReport)
import Infector.Policy.Suites (fastSuites, slowSuites)
import System.Directory (doesFileExist, getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (exitWith)
import System.FilePath (getSearchPath, (</>))
import System.IO (stderr, stdout)

main :: IO ()
main = do
    arguments <- getArgs
    directory <- getCurrentDirectory
    missingRootFiles <- filterM (fmap not . doesFileExist . (directory </>)) repositoryRootFiles
    environment <- Environment directory <$> getSearchPath
    let runDefault :: [Gate] -> IO ()
        runDefault selected = emit . reportResults =<< traverse (runOverDefaultTargets environment) selected
    case parseCommand arguments >>= requireRepositoryRoot missingRootFiles of
        Left failure -> emit (reportUsageFailure failure)
        Right Check -> runDefault gates
        Right CheckPackages -> runDefault packageGates
        Right (Staged files) -> emit =<< runStaged environment files
        Right Format -> runDefault repairs
        Right (CommitMessage path) -> emit . reportResults . pure . Ran (gateName commitMessage) =<< runGate environment commitMessage [Target path]
        Right Test -> emit . suiteRunReport =<< runSuites environment fastSuites
        Right EndToEnd -> emit . suiteRunReport =<< runSuites environment slowSuites
        Right Advisories -> emit =<< runAdvisoryCommand environment
        Right (ReleaseAssets output) -> emit =<< runReleaseAssetsCommand environment output

runOverDefaultTargets :: Environment -> Gate -> IO GateResult
runOverDefaultTargets environment gate = Ran (gateName gate) <$> runGate environment gate (gateDefaultTargets gate)

runStaged :: Environment -> NonEmpty FilePath -> IO Report
runStaged environment files = do
    discoveries <- traverse (discover environment . Target) (toList files)
    case planStaged gates discoveries of
        NothingToCheck -> pure nothingToCheck
        StagedChecks steps -> reportResults <$> traverse runStep (toList steps)
  where
    runStep :: StagedCheck -> IO GateResult
    runStep (CheckCovered gate targets) = Ran (gateName gate) <$> runGate environment gate (toList targets)
    runStep (SkipUncovered name) = pure (Skipped name)

-- | Prints the report as UTF-8 whatever the locale, and exits with its status.
emit :: Report -> IO ()
emit (Report output errors exitCode) = do
    ByteString.hPut stdout (encodeUtf8 output)
    ByteString.hPut stderr (encodeUtf8 errors)
    exitWith exitCode
