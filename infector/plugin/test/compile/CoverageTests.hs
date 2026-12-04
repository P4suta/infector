{-# LANGUAGE OverloadedStrings #-}

module CoverageTests (coverageTests) where

import Control.Monad (forM_, when)
import Data.Kind (Type)
import Data.List (sort, sortOn)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Harness.Session (Harness, Optimisation (O0), PluginUse (WithPlugin), compileWithCoverage)
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import Outcomes (assertCompiled)
import SwitchBuilds (activeEnvironment, instrumentedRequest, patchedCopy, plainRequest, printing, programSession, runProgram, siteId)
import SwitchPrograms (Program (programBaseline, programModules), Site (siteDeclarationPath), activeLines, formSites, forms, mutantRecord)
import System.FilePath (takeBaseName, takeFileName, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase, (@?=))
import Trace.Hpc.Mix (Mix (Mix), MixEntry, readMix)
import Trace.Hpc.Tix (Tix (Tix), TixModule (TixModule), readTix)

coverageTests :: Harness -> TestTree
coverageTests harness =
    testGroup "Haskell Program Coverage" [testGroup (show optimisation) [neutral optimisation, active optimisation] | optimisation <- [minBound .. maxBound]]
  where
    neutral optimisation = testCase "inactive switches preserve source coverage" $
        withWorkspace $ \plain -> withWorkspace $ \instrumented -> do
            buildPlainCoverage plain optimisation forms
            buildSwitchCoverage instrumented optimisation
            expected <- runCovered plain "original" [] (programBaseline forms)
            actual <- runCovered instrumented "inactive" [] (programBaseline forms)
            assertCoverage optimisation expected actual

    active optimisation = testCase "an active arithmetic mutation covers the same guard branch as a source edit" $
        withWorkspace $ \edited -> withWorkspace $ \instrumented -> do
            guardAddition <- case filter ((== "guardSize" :| []) . siteDeclarationPath) formSites of
                [site] -> pure site
                _ -> assertFailure "expected one addition in the size guard"
            patched <- patchedCopy edited forms "Forms.hs" =<< mutantRecord guardAddition
            buildPlainCoverage edited optimisation patched
            buildSwitchCoverage instrumented optimisation
            let output = activeLines forms guardAddition
            expected <- runCovered edited "edited" [] output
            inactive <- runCovered instrumented "inactive" [] (programBaseline forms)
            let guardCoverage :: Coverage -> Maybe [Bool]
                guardCoverage = fmap covered . lookup "Forms"
            assertBool "the source edit must change guard coverage" (guardCoverage expected /= guardCoverage inactive)
            identity <- siteId guardAddition
            actual <- runCovered instrumented "active" (activeEnvironment identity) output
            assertCoverage optimisation expected actual

    buildPlainCoverage workspace optimisation program =
        compileWithCoverage harness (mixDirectory workspace) (plainRequest workspace optimisation program) >>= assertCompiled

    buildSwitchCoverage workspace optimisation = do
        session <- programSession workspace forms ["Forms.hs"]
        compileWithCoverage harness (mixDirectory workspace) (instrumentedRequest WithPlugin workspace optimisation forms session) >>= assertCompiled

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
        assertEqual (name <> " number of source boxes") (length reference) (length observed)
        assertEqual (name <> " source boxes") (map fst reference) (map fst observed)
        assertEqual (name <> " covered boxes") (covered reference) (covered observed)
        when (optimisation == O0) $
            assertEqual (name <> " execution counts") (map snd reference) (map snd observed)

covered :: [(MixEntry, Integer)] -> [Bool]
covered = map ((> 0) . snd)
