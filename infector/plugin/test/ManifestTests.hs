{-# LANGUAGE OverloadedStrings #-}

-- | The manifest encoder: the golden manifest, string escaping, the order of collections, an empty module, and each status.
module ManifestTests (manifestTests) where

import ContractFiles (readContractFile)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import GoldenKeys (
    GoldenKey (goldenOperator, goldenOriginal, goldenReplacement, goldenSpan, goldenVariant),
    emptiedStringLiteral,
    plusToMinus,
 )
import Infector.Protocol.Manifest (
    Manifest (
        Manifest,
        manifestModule,
        manifestMutants,
        manifestPlugin,
        manifestRejected,
        manifestSession,
        manifestSkippedRegions,
        manifestSource,
        manifestStatistics,
        manifestStatus,
        manifestStatusDetail,
        manifestUnit
    ),
    ModuleStatus (Instrumented),
    MutantRecord (
        MutantRecord,
        mutantBinding,
        mutantDeclarationPath,
        mutantOccurrences,
        mutantOperator,
        mutantOriginal,
        mutantReplacement,
        mutantSpan,
        mutantVariant
    ),
    PluginIdentity (PluginIdentity, pluginBuild, pluginVersion),
    RejectedCandidate (
        RejectedCandidate,
        candidateDetail,
        candidateOperator,
        candidateOriginal,
        candidateReason,
        candidateReplacement,
        candidateSpan,
        candidateVariant
    ),
    RejectionReason (CoreLint, LiteralWitnessUnrecognised),
    SkipReason (SpliceOutput),
    SkippedRegion (SkippedRegion, regionReason, regionSpan),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    Statistics (Statistics, statisticsAccepted, statisticsCandidates, statisticsRejected),
    encodeManifest,
 )
import Infector.Protocol.MutantIdentity (SourceSpan, parseOperatorId, parseSourcePath, sourceSpan)
import Infector.Protocol.Session (sessionDigest)
import SessionTests (goldenSessionBytes)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

manifestTests :: TestTree
manifestTests =
    testGroup
        "manifest"
        [ testCase "encodes the representative manifest as fixtures/contract/manifest.json byte for byte" $ do
            expected <- readContractFile "manifest.json"
            manifest <- representativeManifest
            encodeManifest manifest @?= expected
        , escapingTests
        ]

escapingTests :: TestTree
escapingTests =
    testGroup
        "string escaping"
        ( map
            escapes
            [ ("a quotation mark", "say \"hi\"", "say \\\"hi\\\"")
            , ("a backslash", "C:\\dir", "C:\\\\dir")
            , ("a line feed as \\n", "one\ntwo", "one\\ntwo")
            , ("a carriage return as \\r", "one\rtwo", "one\\rtwo")
            , ("a tab as \\t", "one\ttwo", "one\\ttwo")
            , ("a backspace as \\b", "one\btwo", "one\\btwo")
            , ("a form feed as \\f", "one\ftwo", "one\\ftwo")
            , ("U+0000 as \\u0000", "one\NULtwo", "one\\u0000two")
            , ("U+0001 as \\u0001", "one\SOHtwo", "one\\u0001two")
            , ("U+001B with lowercase hexadecimal digits", "one\ESCtwo", "one\\u001btwo")
            , ("U+001F, the last control character", "one\UStwo", "one\\u001ftwo")
            ]
            <> map
                keeps
                [ ("a space", "one two")
                , ("a solidus", "src/Layout.hs")
                , ("U+007F", "one\DELtwo")
                , ("non-ASCII letters", "Größe")
                , ("a character outside the Basic Multilingual Plane", "smile \x1F600")
                , ("U+2028", "one\x2028two")
                ]
        )
  where
    escapes :: (String, Text, Text) -> TestTree
    escapes (description, text, escaped) =
        testCase ("escapes " <> description) $ do
            manifest <- emptyModule
            encodeManifest manifest{manifestUnit = text} @?= emptyModuleJson escaped instrumentedLines

    keeps :: (String, Text) -> TestTree
    keeps (description, text) =
        testCase ("keeps " <> description <> " unescaped") $ do
            manifest <- emptyModule
            encodeManifest manifest{manifestUnit = text} @?= emptyModuleJson text instrumentedLines

-- | A module without candidates, whose unit tests put the text to escape in.
emptyModule :: IO Manifest
emptyModule = do
    session <- sessionDigest <$> goldenSessionBytes
    path <- valid (parseSourcePath "src/Layout/Empty.hs")
    pure
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = "0", pluginBuild = "0f1e2d3c4b5a6978"}
            , manifestSession = session
            , manifestUnit = "layout-0.1.0.0-inplace"
            , manifestModule = "Layout.Empty"
            , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = "8c7d6e5f4a3b2c1d"}
            , manifestStatus = Instrumented
            , manifestStatusDetail = Nothing
            , manifestMutants = []
            , manifestRejected = []
            , manifestSkippedRegions = []
            , manifestStatistics = Statistics{statisticsCandidates = 0, statisticsAccepted = 0, statisticsRejected = 0}
            }

-- | The encoding of 'emptyModule', written by hand, with the unit as it appears between the quotation marks and the lines of the status.
emptyModuleJson :: Text -> [Text] -> ByteString
emptyModuleJson unit statusLines =
    encodeUtf8 . Text.unlines $
        [ "{"
        , "  \"schema\": 1,"
        , "  \"plugin\": {"
        , "    \"version\": \"0\","
        , "    \"build\": \"0f1e2d3c4b5a6978\""
        , "  },"
        , "  \"session\": \"800ecb77ff2d1b1b\","
        , "  \"unit\": \"" <> unit <> "\","
        , "  \"module\": \"Layout.Empty\","
        , "  \"source\": {"
        , "    \"path\": \"src/Layout/Empty.hs\","
        , "    \"hash\": \"8c7d6e5f4a3b2c1d\""
        , "  },"
        ]
            <> statusLines
            <> [ "  \"mutants\": [],"
               , "  \"rejected\": [],"
               , "  \"skipped-regions\": [],"
               , "  \"statistics\": {"
               , "    \"candidates\": 0,"
               , "    \"accepted\": 0,"
               , "    \"rejected\": 0"
               , "  }"
               , "}"
               ]

instrumentedLines :: [Text]
instrumentedLines = ["  \"status\": \"instrumented\","]

{- | Two mutants, one rejected candidate with its replacement and one without, and one skipped region, each collection given out of order.
The mutants are two golden keys, so their ids in the golden manifest are the ids that md5 computed.
-}
representativeManifest :: IO Manifest
representativeManifest = do
    session <- sessionDigest <$> goldenSessionBytes
    path <- valid (parseSourcePath "src/Layout.hs")
    plus <- mutantOf plusToMinus "rowWidth" ["rowWidth"] 1
    literal <- mutantOf emptiedStringLiteral "caption" ["caption", "label"] 2
    boundarySpan <- spanOf (12, 20, 12, 21)
    boundaryOperator <- valid (parseOperatorId "comparison-boundary")
    zeroSpan <- spanOf (14, 9, 14, 10)
    zeroOperator <- valid (parseOperatorId "integer-literal")
    spliceSpan <- spanOf (20, 1, 22, 3)
    pure
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = "0", pluginBuild = "0f1e2d3c4b5a6978"}
            , manifestSession = session
            , manifestUnit = "layout-0.1.0.0-inplace"
            , manifestModule = "Layout"
            , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = "8c7d6e5f4a3b2c1d"}
            , manifestStatus = Instrumented
            , manifestStatusDetail = Nothing
            , manifestMutants = [literal, plus]
            , manifestRejected =
                [ RejectedCandidate
                    { candidateOperator = zeroOperator
                    , candidateVariant = "zero-to-one"
                    , candidateSpan = zeroSpan
                    , candidateOriginal = "0"
                    , candidateReplacement = Nothing
                    , candidateReason = LiteralWitnessUnrecognised
                    , candidateDetail = ""
                    }
                , RejectedCandidate
                    { candidateOperator = boundaryOperator
                    , candidateVariant = "less-to-less-equal"
                    , candidateSpan = boundarySpan
                    , candidateOriginal = "<"
                    , candidateReplacement = Just "<="
                    , candidateReason = CoreLint
                    , candidateDetail = "Core Lint failed: ‘(<=)’ has the wrong dictionary\n\tat \ESC[1msrc/Layout.hs:12:20\ESC[0m"
                    }
                ]
            , manifestSkippedRegions = [SkippedRegion{regionSpan = spliceSpan, regionReason = SpliceOutput}]
            , manifestStatistics = Statistics{statisticsCandidates = 4, statisticsAccepted = 2, statisticsRejected = 2}
            }

-- | The mutant of a golden key whose path is @src/Layout.hs@, with its enclosing binding, its declaration path, and its occurrence count.
mutantOf :: GoldenKey -> Text -> [Text] -> Int -> IO MutantRecord
mutantOf golden binding declarationPath occurrences = do
    operator <- valid (parseOperatorId (goldenOperator golden))
    keySpan <- spanOf (goldenSpan golden)
    pure
        MutantRecord
            { mutantOperator = operator
            , mutantVariant = goldenVariant golden
            , mutantSpan = keySpan
            , mutantOriginal = goldenOriginal golden
            , mutantReplacement = goldenReplacement golden
            , mutantBinding = binding
            , mutantDeclarationPath = declarationPath
            , mutantOccurrences = occurrences
            }

spanOf :: (Int, Int, Int, Int) -> IO SourceSpan
spanOf (startLine, startColumn, endLine, endColumn) = valid (sourceSpan startLine startColumn endLine endColumn)

valid :: (Show rejection) => Either rejection a -> IO a
valid = either (\rejection -> assertFailure ("a manifest fixture holds a rejected field: " <> show rejection)) pure
