{-# LANGUAGE OverloadedStrings #-}

module StrykerCampaign (strykerTests) where

import BoundaryCampaign (withEligibility)
import CapturedRun (CapturedRun (runExitCode, runStandardError), describeRun)
import Data.Aeson (Object, Value, eitherDecodeFileStrict, withObject, (.:))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString qualified as Bytes
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf16LE, encodeUtf16LE)
import Data.Text.IO qualified as TextIO
import NativeReport (Mutant (mutantId, mutantOperator, mutantOriginal, mutantReplacement, mutantSpan), SourceSpan (SourceSpan))
import System.Directory (createDirectoryLink, doesDirectoryExist)
import System.Exit (ExitCode (ExitFailure))
import System.FilePath (takeDirectory, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

strykerTests :: TestTree
strykerTests =
    testGroup
        "Stryker reports"
        [ testCase "reconstructs one multiline condition from both reports" $
            withEligibility $ \project run -> do
                let first, predicate :: Text
                    first = "eligible age threshold = if {- 😀 -}\t"
                    predicate = "(age\n\t>= threshold)"
                    replacement = "not (" <> predicate <> ")"
                    source = Text.unlines ["{-# OPTIONS_GHC -Wno-tabs #-}", "module Eligibility where", first <> predicate <> " then True else False"]
                    output = project </> "stryker.json"
                TextIO.writeFile (project </> "src/Eligibility.hs") source
                (result, mutants) <- run ["--report", "stryker=" <> output]
                case filter ((== "condition-negation") . mutantOperator) mutants of
                    [mutant] -> do
                        let native = mutantSpan mutant
                            patched = Text.replace predicate replacement source
                        assertEqual (describeRun result) (predicate, replacement) (mutantOriginal mutant, mutantReplacement mutant)
                        nativeSource <- readValue (takeDirectory project </> "report.json") >>= parse nativeSourceText
                        nativeSource @?= source
                        patchAt ghcPrefix native replacement nativeSource @?= patched
                        (strykerSource, edits) <- readValue output >>= parse strykerFile
                        strykerSource @?= source
                        case [(site, edit) | (identifier, site, edit) <- edits, identifier == mutantId mutant] of
                            [(location, edit)] -> patchAt viewerPrefix location edit strykerSource @?= patched
                            _ -> assertFailure "expected the same mutant ID in both reports"
                    _ -> assertFailure (describeRun result)
        , testCase "rejects destinations shared through a directory alias before running Cabal" $
            withEligibility $ \project run -> do
                let alias = project </> "linked"
                createDirectoryLink (takeDirectory project) alias
                (result, _) <- run ["--report", "stryker=linked/report.json"]
                assertEqual (describeRun result) (ExitFailure 64) (runExitCode result)
                assertBool (describeRun result) ("same report destination" `Text.isInfixOf` runStandardError result)
                doesDirectoryExist (project </> "dist-infector") >>= (@?= False)
        ]
  where
    readValue :: FilePath -> IO Value
    readValue path = eitherDecodeFileStrict path >>= either assertFailure pure
    parse :: (Value -> Parser a) -> Value -> IO a
    parse parser = either assertFailure pure . parseEither parser

nativeSourceText :: Value -> Parser Text
nativeSourceText = withObject "native report" $ \report -> do
    files <- report .: "files"
    case files of
        [file] -> withObject "native file" (.: "source") file
        _ -> fail "expected one mutable file"

strykerFile :: Value -> Parser (Text, [(Text, SourceSpan, Text)])
strykerFile = withObject "Stryker report" $ \report -> do
    files <- report .: "files"
    file <- files .: "src/Eligibility.hs"
    edits <- file .: "mutants"
    (,) <$> file .: "source" <*> traverse edit edits
  where
    edit :: Object -> Parser (Text, SourceSpan, Text)
    edit mutant = do
        location <- mutant .: "location"
        start <- location .: "start"
        end <- location .: "end"
        span' <- SourceSpan <$> start .: "line" <*> start .: "column" <*> end .: "line" <*> end .: "column"
        (,,) <$> mutant .: "id" <*> pure span' <*> mutant .: "replacement"

patchAt :: (Int -> Text -> Text) -> SourceSpan -> Text -> Text -> Text
patchAt prefix (SourceSpan a b c d) replacement source =
    let rows = Text.splitOn "\n" source
        start = rows !! (a - 1)
        end = rows !! (c - 1)
     in Text.intercalate "\n" (take (a - 1) rows <> [prefix b start <> replacement <> Text.drop (Text.length (prefix d end)) end] <> drop c rows)

ghcPrefix :: Int -> Text -> Text
ghcPrefix column = Text.pack . go 1 . Text.unpack
  where
    go pos (ch : rest) | pos < column = ch : go (if ch == '\t' then pos + 8 - (pos - 1) `mod` 8 else pos + 1) rest
    go _ _ = []

viewerPrefix :: Int -> Text -> Text
viewerPrefix column = decodeUtf16LE . Bytes.take ((column - 1) * 2) . encodeUtf16LE
