{-# LANGUAGE OverloadedStrings #-}

{- | Operators that aren't candidates, each paired with accepted sites in the same session.
They're a unary negation, a module's own operator named like the Prelude's plus sign, and a plus sign in a module outside the mutable set.
-}
module NonCandidateTests (nonCandidateTests) where

import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Text qualified as Text
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (Workspace, withWorkspace)
import PluginSessions (SessionFile, assertOnlyManifests)
import SwitchBuilds (activeEnvironment, buildInstrumented, moduleManifest, printing, runProgram)
import SwitchPrograms (
    Occurrence (occurrenceFile),
    Program (programBaseline),
    Site (siteOccurrence, siteVariant),
    Variant (PlusToMinus),
    activeLines,
    mutantIdFor,
    mutantRecord,
    nonCandidateSites,
    notCandidates,
    outsidePlus,
    ownPlus,
 )
import System.FilePath (dropExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

nonCandidateTests :: Harness -> TestTree
nonCandidateTests harness =
    testGroup "not candidates" $
        [ manifestTest harness "lists no candidate for a unary negation beside an accepted plus sign" ["Negation.hs"]
        , manifestTest
            harness
            "lists no candidate for a module's own operator named like the Prelude's plus sign, and writes no manifest for a module outside the mutable set, beside an accepted plus sign"
            ["Negation.hs", "OwnPlus.hs"]
        ]
            <> [behaviourTest harness optimisation | optimisation <- [minBound .. maxBound]]

{- | With the module of the negation and the module of the own operator mutable, a run without a variable prints the baseline.
Runs with the ids that the module's own operator and the plus sign outside the mutable set would have as mutants print it too.
A run with the accepted site's id changes that site's line alone, so the negation's line never changes.
-}
behaviourTest :: Harness -> Optimisation -> TestTree
behaviourTest harness optimisation =
    testCase ("switches neither a negation, nor a module's own operator, nor a module outside the mutable set, at " <> show optimisation) . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace optimisation notCandidates ["Negation.hs", "OwnPlus.hs"]
        plain <- runProgram workspace []
        plain @?= printing (programBaseline notCandidates)
        for_ [ownPlus, outsidePlus] $ \occurrence -> do
            mutant <- mutantIdFor PlusToMinus occurrence
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (programBaseline notCandidates)
        for_ nonCandidateSites $ \site -> do
            mutant <- mutantIdFor (siteVariant site) (siteOccurrence site)
            run <- runProgram workspace (activeEnvironment mutant)
            run @?= printing (activeLines notCandidates site)

{- | The session makes these files of the fixture mutable, and the output directory holds exactly their manifests.
Each manifest lists the module's accepted sites, if any, and no rejected candidate.
-}
manifestTest :: Harness -> String -> [FilePath] -> TestTree
manifestTest harness description mutable =
    testCase description . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 notCandidates mutable
        assertOnlyManifests workspace result =<< traverse (expectedFor workspace session) mutable

-- | The name of the module in this file of the fixture, and the manifest that lists its accepted sites.
expectedFor :: Workspace -> SessionFile -> FilePath -> IO (String, ByteString)
expectedFor workspace session file = do
    mutants <- traverse mutantRecord [site | site <- nonCandidateSites, occurrenceFile (siteOccurrence site) == file]
    (moduleName,) <$> moduleManifest workspace session notCandidates (Text.pack moduleName) file mutants []
  where
    moduleName :: String
    moduleName = dropExtension file
