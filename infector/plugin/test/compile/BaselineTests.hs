{- | The switch fixture programs without the plugin: the lines that each prints, and the text at each occurrence that a test names.
They pass whatever the plugin does, so a failure here means that the expectations of the switch tests are wrong.
-}
module BaselineTests (baselineTests) where

import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (withWorkspace)
import Infector.Protocol.SourceText (sourceText, spanText)
import SwitchBuilds (buildPlain, printing, runProgram)
import SwitchPrograms (
    Occurrence (occurrenceFile, occurrenceText),
    Program (programBaseline, programDirectory),
    absorbed,
    activation,
    booleanFixity,
    collision,
    forms,
    laziness,
    multiWayIf,
    namedOccurrences,
    negation,
    notCandidates,
    occurrenceSpan,
    positions,
    preprocessed,
    rejections,
    scope,
    shadowing,
    traced,
    uncovered,
    unrepresentable,
    validation,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

baselineTests :: Harness -> TestTree
baselineTests harness =
    testGroup
        "switch fixtures"
        ( [ baselineTest harness program optimisation
          | program <- [forms, activation, rejections, notCandidates, uncovered, multiWayIf, booleanFixity, unrepresentable, traced, laziness, absorbed, collision, preprocessed, positions, scope, shadowing, negation, validation]
          , optimisation <- [minBound .. maxBound]
          ]
            <> [occurrenceTest program occurrences | (program, occurrences) <- namedOccurrences]
        )

baselineTest :: Harness -> Program -> Optimisation -> TestTree
baselineTest harness program optimisation =
    testCase ("prints the baseline of " <> programDirectory program <> " without the plugin at " <> show optimisation) . withWorkspace $ \workspace -> do
        buildPlain harness workspace optimisation program
        run <- runProgram workspace []
        run @?= printing (programBaseline program)

{- | Each occurrence's span covers its text in the program's source file.
The text follows the column rule of @spanText@, so a tab, a byte order mark, and a character beyond ASCII count as GHC counts them.
-}
occurrenceTest :: Program -> [Occurrence] -> TestTree
occurrenceTest program occurrences =
    testCase ("finds the text of each occurrence that a test names in the sources of " <> programDirectory program) $ do
        found <- traverse (textAt program) occurrences
        found @?= map occurrenceText occurrences

textAt :: Program -> Occurrence -> IO Text
textAt program occurrence = do
    bytes <- ByteString.readFile path
    text <- maybe (assertFailure (path <> " isn't UTF-8")) pure (sourceText bytes)
    site <- occurrenceSpan occurrence
    maybe (assertFailure (path <> " has no text at " <> show occurrence)) pure (spanText text site)
  where
    path :: FilePath
    path = programDirectory program </> occurrenceFile occurrence
