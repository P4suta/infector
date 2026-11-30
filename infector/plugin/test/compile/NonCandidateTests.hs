{-# LANGUAGE OverloadedStrings #-}

{- | Operators that aren't candidates, each paired with accepted sites in the same session.
They're a unary negation, a module's own operator named like the Prelude's plus sign, and a plus sign in a module outside the mutable set.
-}
module NonCandidateTests (nonCandidateTests) where

import Data.ByteString (ByteString)
import Data.Text qualified as Text
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (Workspace, withWorkspace)
import PluginSessions (SessionFile, assertOnlyManifests)
import SwitchBuilds (buildInstrumented, moduleManifest)
import SwitchPrograms (Occurrence (occurrenceFile), Site (siteOccurrence), mutantRecord, nonCandidateSites, notCandidates)
import System.FilePath (dropExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

nonCandidateTests :: Harness -> TestTree
nonCandidateTests harness =
    testGroup
        "not candidates"
        [ manifestTest harness "lists no candidate for a unary negation beside an accepted plus sign" ["Negation.hs"]
        , manifestTest harness "lists no candidate for an operator of the module named like the Prelude's plus sign, beside the Prelude's minus sign" ["OwnPlus.hs"]
        , manifestTest harness "writes no manifest for a module outside the mutable set, beside the manifests of two mutable modules" ["Negation.hs", "OwnPlus.hs"]
        ]

{- | The session makes these files of the fixture mutable, and the output directory holds exactly their manifests.
Each manifest lists the module's accepted site and no rejected candidate.
-}
manifestTest :: Harness -> String -> [FilePath] -> TestTree
manifestTest harness description mutable =
    testCase description . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 notCandidates mutable
        assertOnlyManifests workspace result =<< traverse (expectedFor workspace session) mutable

-- | The name of the module in this file of the fixture, and the manifest that lists its accepted site.
expectedFor :: Workspace -> SessionFile -> FilePath -> IO (String, ByteString)
expectedFor workspace session file = do
    mutants <- traverse mutantRecord [site | site <- nonCandidateSites, occurrenceFile (siteOccurrence site) == file]
    (moduleName,) <$> moduleManifest workspace session notCandidates (Text.pack moduleName) file mutants []
  where
    moduleName :: String
    moduleName = dropExtension file
