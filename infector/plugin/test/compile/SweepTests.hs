{-# LANGUAGE OverloadedStrings #-}

{- | The sweeps over every switch program with every module of it mutable, at @-O0@ and @-O1@, through the oracle.
Each case builds a program with the plugin and compares observed runs of its executable with observed runs of builds without the plugin.
-}
module SweepTests (sweepTests) where

import Control.Exception (try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as Char8
import Data.Foldable (find, fold, for_)
import Data.List (isInfixOf, isPrefixOf)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Traversable (for)
import Harness.Observation (Observation (Finished), comparisonDeadline, firstDifference, observeRun)
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (Workspace (workspaceRoot), withWorkspace)
import Infector.Protocol.Manifest (MutantRecord (mutantOriginal, mutantReplacement, mutantSpan))
import Infector.Protocol.SourceText (PatchRefusal (OriginalDiffers, SpanOutsideSource))
import PluginSessions (SessionFile, assertOnlyManifests)
import SwitchBuilds (activeEnvironment, buildInstrumented, buildPlain, executableIn, moduleManifest, patchedCopy, siteId)
import SwitchPrograms (
    ExpectedModule (expectedFile, expectedRejected, expectedSites),
    Occurrence (Occurrence, occurrenceEndColumn, occurrenceFile, occurrenceLine, occurrenceStartColumn),
    Program (programDirectory, programModules),
    Site (Site, siteChanges, siteDescription, siteOccurrence),
    SweptProgram (sweptModules, sweptProgram),
    Variant (PlusToMinus),
    activeLines,
    forms,
    mutantRecord,
    neverCalledSite,
    occurrenceSpan,
    operatorAt,
    sweptPrograms,
    traced,
    untakenBranchSite,
 )
import System.Exit (ExitCode (ExitSuccess))
import System.FilePath (dropExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, HUnitFailure (HUnitFailure), assertBool, assertEqual, assertFailure, testCase, (@?=))

sweepTests :: Harness -> TestTree
sweepTests harness = testGroup "sweeps" [neutralitySweep harness, fidelitySweep harness, patchedCopyTests]

{- | Neutrality: with every module mutable and no variable, the run of the instrumented build doesn't differ from the run of the build without the plugin.
The same holds for the sessions that make one module mutable alone: @Forms.hs@, @Arithmetic.hs@, and @Lazy.hs@.
A case whose mutable modules hold a site that changes a printed line also activates the first such site's mutant in the same build.
That run must print the lines that the site changes, so a plugin that switches nothing fails the case.
-}
neutralitySweep :: Harness -> TestTree
neutralitySweep harness =
    testGroup "neutrality" $
        [neutralityCase harness swept (programModules (sweptProgram swept)) optimisation | swept <- sweptPrograms, optimisation <- [minBound .. maxBound]]
            <> [ neutralityCase harness swept [file] optimisation
               | swept <- sweptPrograms
               , file <- programModules (sweptProgram swept)
               , file `elem` ["Forms.hs", "Arithmetic.hs", "Lazy.hs"]
               , optimisation <- [minBound .. maxBound]
               ]

neutralityCase :: Harness -> SweptProgram -> [FilePath] -> Optimisation -> TestTree
neutralityCase harness swept mutable optimisation =
    testCase ("runs like the build without the plugin when no variable is set, with " <> mutableSet <> ", for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \plainWorkspace -> withWorkspace $ \workspace -> do
            buildPlain harness plainWorkspace optimisation program
            _ <- buildInstrumented harness workspace optimisation program mutable
            plain <- observe plainWorkspace []
            instrumented <- observe workspace []
            assertEqual "the first difference of the plain run and the instrumented run" Nothing (firstDifference plain instrumented)
            for_ (controlSite swept mutable) $ \site -> do
                mutant <- siteId site
                active <- observe workspace (activeEnvironment mutant)
                assertEqual
                    ("the first difference of the lines that " <> siteDescription site <> " changes and the run with its mutant active")
                    Nothing
                    (firstDifference (printing (activeLines program site)) active)
  where
    program :: Program
    program = sweptProgram swept

    mutableSet :: String
    mutableSet
        | mutable == programModules program = "every module mutable"
        | otherwise = unwords mutable <> " alone mutable"

{- | Fidelity: with every module mutable, the run with a mutant active doesn't differ from the run of the patched build.
The patched build compiles a copy of the program's sources with that mutant's replacement in place, without the plugin.
The copy's patch takes the span, the original, and the replacement from the expected record.
The case first expects the manifest of each module to be the encoder's output for the module's expected records.
Where the site changes a printed line, the active run must also differ from the run without a variable, so a plugin that switches nothing fails the case.
The case covers every accepted mutant of the program, and it names each mutant that fails at once.
A mutant whose site the run never reaches runs like the program without a variable, whatever the plugin puts at its site.
The unrepresentable program keeps no mutant, so the sweep has no case for it.
-}
fidelitySweep :: Harness -> TestTree
fidelitySweep harness =
    testGroup
        "fidelity"
        [fidelityCase harness swept optimisation | swept <- sweptPrograms, isJust (sweptModules swept), optimisation <- [minBound .. maxBound]]

fidelityCase :: Harness -> SweptProgram -> Optimisation -> TestTree
fidelityCase harness swept optimisation =
    testCase ("runs each mutant like the build without the plugin of the patched sources, with every module mutable, for " <> programDirectory program <> " at " <> show optimisation)
        . withWorkspace
        $ \workspace -> do
            (result, session) <- buildInstrumented harness workspace optimisation program (programModules program)
            assertOnlyManifests workspace result =<< traverse (expectedManifest workspace session program) modules
            inactive <- observe workspace []
            failures <- for [(expectedFile expected, site) | expected <- modules, site <- expectedSites expected] $ \(file, site) -> do
                record <- mutantRecord site
                mutant <- siteId site
                active <- observe workspace (activeEnvironment mutant)
                reference <- withWorkspace $ \patchedWorkspace -> do
                    patched <- patchedCopy patchedWorkspace program file record
                    buildPlain harness patchedWorkspace optimisation patched
                    observe patchedWorkspace []
                pure $
                    [siteDescription site <> ": the active run and the patched run differ: " <> show difference | Just difference <- [firstDifference active reference]]
                        <> [ siteDescription site <> ": the active run doesn't differ from the run without a variable"
                           | not (null (siteChanges site))
                           , isNothing (firstDifference inactive active)
                           ]
            assertEqual "the mutants whose active runs differ from their patched builds' runs, or change nothing that their sites change" [] (concat failures)
  where
    program :: Program
    program = sweptProgram swept

    modules :: [ExpectedModule]
    modules = fold (sweptModules swept)

{- | The patched copy that the fidelity sweep builds for each mutant, given expected records directly.
A copy that patches elsewhere or ignores a refusal thus fails here, also for a mutant whose site the run never reaches.
-}
patchedCopyTests :: TestTree
patchedCopyTests =
    testGroup
        "patched copy"
        ( [ testCase ("puts the replacement of " <> siteDescription site <> " at its span and keeps every other byte of the program's files") (patchedBytes program site)
          | (program, site) <- [(forms, topLevelVariableSite), (traced, untakenBranchSite), (traced, neverCalledSite)]
          ]
            <> [testCase "fails the test with the refusal for another original at the span or a span outside the file" refusedPatches]
        )

-- | The site of @40 + 2@ in the top-level variable of 'forms', as 'formSites' holds it.
topLevelVariableSite :: Site
topLevelVariableSite = Site "the plus sign of 40 + 2" PlusToMinus (operatorAt "Forms.hs" PlusToMinus 25 18) ("variableSum" :| []) []

{- | The copy lies in the workspace, and its file of the site holds the program's bytes with the replacement in place of the span's bytes.
Its other files hold the program's bytes.
The program's own files stay as they were.
The fixtures hold ASCII alone, so a column counts bytes.
-}
patchedBytes :: Program -> Site -> Assertion
patchedBytes program site = withWorkspace $ \workspace -> do
    before <- traverse (ByteString.readFile . (programDirectory program </>)) (programModules program)
    record <- mutantRecord site
    patched <- patchedCopy workspace program file record
    after <- traverse (ByteString.readFile . (programDirectory program </>)) (programModules program)
    assertBool "the patched copy changed the program's own files" (after == before)
    assertBool ("the copy " <> programDirectory patched <> " lies outside the workspace") ((workspaceRoot workspace <> "/") `isPrefixOf` programDirectory patched)
    copies <- traverse (ByteString.readFile . (programDirectory patched </>)) (programModules program)
    copies @?= [if name == file then spliced (encodeUtf8 (mutantReplacement record)) bytes else bytes | (name, bytes) <- zip (programModules program) before]
  where
    file :: FilePath
    file = occurrenceFile (siteOccurrence site)

    spliced :: ByteString -> ByteString -> ByteString
    spliced replacement bytes = ByteString.take start bytes <> replacement <> ByteString.drop end bytes
      where
        lineStart, start, end :: Int
        lineStart = ByteString.length (Char8.unlines (take (occurrenceLine (siteOccurrence site) - 1) (Char8.lines bytes)))
        start = lineStart + occurrenceStartColumn (siteOccurrence site) - 1
        end = lineStart + occurrenceEndColumn (siteOccurrence site) - 1

{- | A record whose original isn't the text at its span, and a record whose span lies beyond the file's end, each fail the test.
The failure's message shows the refusal of @patchSpan@.
-}
refusedPatches :: Assertion
refusedPatches = do
    record <- mutantRecord topLevelVariableSite
    beyond <- occurrenceSpan (Occurrence "Forms.hs" 200 1 2 "")
    for_ [(record{mutantOriginal = "*"}, OriginalDiffers "+"), (record{mutantSpan = beyond}, SpanOutsideSource)] $ \(refused, refusal) -> withWorkspace $ \workspace -> do
        outcome <- try (patchedCopy workspace forms "Forms.hs" refused)
        case outcome of
            Left (HUnitFailure _ message) -> assertBool ("the failure doesn't show " <> show refusal <> ": " <> message) (show refusal `isInfixOf` message)
            Right copy -> assertFailure ("the patched copy accepted a record that patchSpan refuses with " <> show refusal <> ", in " <> programDirectory copy)

-- | The name of the module in the expected module's file, and the manifest that the encoder gives for the module's expected records.
expectedManifest :: Workspace -> SessionFile -> Program -> ExpectedModule -> IO (String, ByteString)
expectedManifest workspace session program expected = do
    mutants <- traverse mutantRecord (expectedSites expected)
    rejected <- sequence (expectedRejected expected)
    (moduleName,) <$> moduleManifest workspace session program (Text.pack moduleName) (expectedFile expected) mutants rejected
  where
    moduleName :: String
    moduleName = dropExtension (expectedFile expected)

-- | The first site in these mutable files of the program that changes a printed line, whose activation the neutrality case checks.
controlSite :: SweptProgram -> [FilePath] -> Maybe Site
controlSite swept mutable =
    find (not . null . siteChanges) (concatMap expectedSites (filter ((`elem` mutable) . expectedFile) (fold (sweptModules swept))))

-- | Observes a run of the executable that the workspace's build linked, with exactly this environment, under the comparison deadline.
observe :: Workspace -> [(String, String)] -> IO Observation
observe workspace = observeRun comparisonDeadline (executableIn workspace) []

-- | The observation of a run that prints these lines, each ended by a line feed, writes nothing to standard error, and exits successfully.
printing :: [String] -> Observation
printing printed = Finished ExitSuccess (Char8.pack (unlines printed)) ""
