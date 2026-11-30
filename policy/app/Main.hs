-- | The developer command, which gathers the host facts, runs the gates that its command line selects, and prints the report.
module Main (main) where

import Data.ByteString qualified as ByteString
import Data.Text.Encoding (encodeUtf8)
import Infector.Policy.Command (Command (Check), parseCommand)
import Infector.Policy.Gate (Environment (Environment), Gate (gateDefaultTargets, gateName))
import Infector.Policy.Gates (gates)
import Infector.Policy.Report (GateResult (Ran), Report (Report), reportResults, reportUsageFailure)
import Infector.Policy.Run (runGate)
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.FilePath (getSearchPath)
import System.IO (stderr, stdout)

main :: IO ()
main = do
    arguments <- getArgs
    environment <- Environment <$> getCurrentDirectory <*> getSearchPath
    case parseCommand arguments of
        Left failure -> emit (reportUsageFailure failure)
        Right Check -> emit . reportResults =<< traverse (runOverDefaultTargets environment) gates
        Right _ -> exitWith (ExitFailure 1)

runOverDefaultTargets :: Environment -> Gate -> IO GateResult
runOverDefaultTargets environment gate = Ran (gateName gate) <$> runGate environment gate (gateDefaultTargets gate)

-- | Prints the report as UTF-8 whatever the locale, and exits with its status.
emit :: Report -> IO ()
emit (Report output errors exitCode) = do
    ByteString.hPut stdout (encodeUtf8 output)
    ByteString.hPut stderr (encodeUtf8 errors)
    exitWith exitCode
