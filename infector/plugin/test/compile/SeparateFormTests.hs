{-# LANGUAGE OverloadedStrings #-}

{- | Covered forms whose sites live in modules of their own in the forms program, beside @Forms.hs@.
Each module turns on an extension that changes how GHC delivers its site to the traversal.
-}
module SeparateFormTests (separateFormTests) where

import Data.Text qualified as Text
import Harness.Session (Harness, Optimisation (O0))
import Harness.Workspace (withWorkspace)
import PluginSessions (assertOnlyManifest)
import SwitchBuilds (activeEnvironment, buildInstrumented, moduleManifest, printing, runProgram)
import SwitchPrograms (
    Occurrence (occurrenceFile),
    Site (siteDescription, siteOccurrence, siteVariant),
    activeLines,
    forms,
    lexicalSectionSite,
    monomorphicSite,
    mutantIdFor,
    mutantRecord,
 )
import System.FilePath (dropExtension)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

separateFormTests :: Harness -> TestTree
separateFormTests harness =
    testGroup
        "forms in modules of their own"
        (concat [manifestTest harness site : [activationTest harness optimisation site | optimisation <- [minBound .. maxBound]] | site <- [monomorphicSite, lexicalSectionSite]])

-- | The manifest of the site's module, the only mutable module of the session, lists the site's mutant alone.
manifestTest :: Harness -> Site -> TestTree
manifestTest harness site =
    testCase ("lists the mutant of " <> siteDescription site) . withWorkspace $ \workspace -> do
        (result, session) <- buildInstrumented harness workspace O0 forms [file]
        mutant <- mutantRecord site
        assertOnlyManifest workspace result moduleName =<< moduleManifest workspace session forms (Text.pack moduleName) file [mutant] []
  where
    file :: FilePath
    file = occurrenceFile (siteOccurrence site)

    moduleName :: String
    moduleName = dropExtension file

-- | The executable with the site's id in @INFECTOR_ACTIVE@ changes the site's line alone.
activationTest :: Harness -> Optimisation -> Site -> TestTree
activationTest harness optimisation site =
    testCase ("switches " <> siteDescription site <> " and changes its line alone at " <> show optimisation) . withWorkspace $ \workspace -> do
        _ <- buildInstrumented harness workspace optimisation forms [occurrenceFile (siteOccurrence site)]
        mutant <- mutantIdFor (siteVariant site) (siteOccurrence site)
        run <- runProgram workspace (activeEnvironment mutant)
        run @?= printing (activeLines forms site)
