{- | The switch fixture programs without the plugin: the lines that each prints, and the text at each occurrence that a test names.
They pass whatever the plugin does, so a failure here means that the expectations of the switch tests are wrong.
-}
module BaselineTests (baselineTests) where

import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Harness.Session (Harness, Optimisation)
import Harness.Workspace (withWorkspace)
import SwitchBuilds (buildPlain, printing, runProgram)
import SwitchPrograms (
    Occurrence (occurrenceEndColumn, occurrenceFile, occurrenceLine, occurrenceStartColumn, occurrenceText),
    Program (programBaseline, programDirectory),
    absorbed,
    activation,
    collision,
    forms,
    laziness,
    namedOccurrences,
    notCandidates,
    preprocessed,
    rejections,
    traced,
    uncovered,
    unrepresentable,
 )
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

baselineTests :: Harness -> TestTree
baselineTests harness =
    testGroup
        "switch fixtures"
        ( [ baselineTest harness program optimisation
          | program <- [forms, activation, rejections, notCandidates, uncovered, unrepresentable, traced, laziness, absorbed, collision, preprocessed]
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
The fixtures hold neither tabs nor characters outside ASCII, so GHC's columns count the characters of a line.
-}
occurrenceTest :: Program -> [Occurrence] -> TestTree
occurrenceTest program occurrences =
    testCase ("finds the text of each occurrence that a test names in the sources of " <> programDirectory program) $ do
        found <- traverse (textAt program) occurrences
        found @?= map occurrenceText occurrences

textAt :: Program -> Occurrence -> IO Text
textAt program occurrence = do
    bytes <- ByteString.readFile path
    text <- either (\problem -> assertFailure (path <> " isn't UTF-8: " <> show problem)) pure (decodeUtf8' bytes)
    case drop (occurrenceLine occurrence - 1) (Text.lines text) of
        line : _
            | Text.all (\character -> character /= '\t' && character < '\x80') line ->
                pure (Text.take (occurrenceEndColumn occurrence - occurrenceStartColumn occurrence) (Text.drop (occurrenceStartColumn occurrence - 1) line))
            | otherwise -> assertFailure ("line " <> show (occurrenceLine occurrence) <> " of " <> path <> " holds a tab or a character outside ASCII")
        [] -> assertFailure (path <> " has no line " <> show (occurrenceLine occurrence))
  where
    path :: FilePath
    path = programDirectory program </> occurrenceFile occurrence
