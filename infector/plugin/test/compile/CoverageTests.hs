module CoverageTests (coverageTests) where

import Control.Monad (forM_, when)
import Data.Kind (Type)
import Data.List (sort, sortOn)
import Harness.Session (Harness, Optimisation (O0), PluginUse (WithPlugin), compileWithCoverage)
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import Outcomes (assertCompiled)
import SwitchBuilds (instrumentedRequest, plainRequest, printing, programSession, runProgram)
import SwitchPrograms (Program (programBaseline, programModules), forms)
import System.FilePath (takeBaseName, takeFileName, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertEqual, assertFailure, testCase, (@?=))
import Trace.Hpc.Mix (Mix (Mix), MixEntry, readMix)
import Trace.Hpc.Tix (Tix (Tix), TixModule (TixModule), readTix)

coverageTests :: Harness -> TestTree
coverageTests harness =
    testGroup "Haskell Program Coverage" [neutral optimisation | optimisation <- [minBound .. maxBound]]
  where
    neutral optimisation = testCase ("inactive switches preserve source coverage at " <> show optimisation) $
        withWorkspace $ \plain -> withWorkspace $ \instrumented -> do
            compileWithCoverage harness (mixDirectory plain) (plainRequest plain optimisation forms) >>= assertCompiled
            session <- programSession instrumented forms ["Forms.hs"]
            compileWithCoverage harness (mixDirectory instrumented) (instrumentedRequest WithPlugin instrumented optimisation forms session) >>= assertCompiled
            expected <- runCovered plain "original" [] (programBaseline forms)
            actual <- runCovered instrumented "inactive" [] (programBaseline forms)
            assertCoverage optimisation expected actual

type Coverage :: Type
type Coverage = [(String, [(MixEntry, Integer)])]

mixDirectory :: Workspace -> FilePath
mixDirectory workspace = workspaceRoot workspace </> "mix"

runCovered :: Workspace -> String -> [(String, String)] -> [String] -> IO Coverage
runCovered workspace name environment output = do
    let path = workspaceRoot workspace </> name <> ".tix"
    result <- runProgram workspace (("HPCTIXFILE", path) : environment)
    result @?= printing output
    Tix modules <- readTix path >>= maybe (assertFailure ("missing coverage counts in " <> path)) pure
    recorded <- sortOn fst <$> traverse readModule modules
    map fst recorded @?= sort (map takeBaseName (programModules forms))
    pure recorded
  where
    readModule tix@(TixModule unitModule _ size counts) = do
        Mix _ _ _ _ entries <- readMix [mixDirectory workspace] (Right tix)
        length entries @?= size
        length counts @?= size
        pure (takeFileName unitModule, zip entries counts)

assertCoverage :: Optimisation -> Coverage -> Coverage -> Assertion
assertCoverage optimisation expected actual = do
    map fst actual @?= map fst expected
    forM_ (zip expected actual) $ \((name, reference), (_, observed)) -> do
        assertEqual (name <> " source boxes") (map fst reference) (map fst observed)
        assertEqual (name <> " covered boxes") (map ((> 0) . snd) reference) (map ((> 0) . snd) observed)
        when (optimisation == O0) $
            assertEqual (name <> " execution counts") (map snd reference) (map snd observed)
