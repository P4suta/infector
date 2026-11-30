{-# LANGUAGE OverloadedStrings #-}

-- | The manifest reader: the manifests that it reads, and the bytes that it refuses at each of its four steps.
module ManifestFileTests (manifestFileTests) where

import Control.Monad ((>=>))
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import EncodingEdits (replaceOnce)
import Infector.Core.ManifestFile (ManifestDecodeFailure (MalformedJson, UnsupportedSchema), decodeManifest)
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Manifest (
    Manifest (Manifest, manifestModule, manifestOutcome, manifestPlugin, manifestSession, manifestSource, manifestUnit),
    ModuleOutcome (InternalError),
    PluginIdentity (PluginIdentity, pluginBuild, pluginVersion),
    SourceFile (SourceFile, sourceFileHash, sourceFilePath),
    encodeManifest,
 )
import Infector.Protocol.MutantIdentity (parseSourcePath)
import Infector.Protocol.Session (sessionDigest)
import SharedContractFiles (readSharedContractFile)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

manifestFileTests :: TestTree
manifestFileTests =
    testGroup
        "manifest file"
        [ acceptedTests
        , malformedTests
        , schemaTests
        ]

acceptedTests :: TestTree
acceptedTests =
    testGroup
        "accepted"
        [ testCase "reads the shared golden manifest as a manifest that the encoder writes as the golden's bytes" $ do
            golden <- goldenBytes
            encodeManifest <$> decodeManifest golden @?= Right golden
        , testCase "reads the encoding of an internal error as that manifest with its detail" $ do
            manifest <- internalErrorManifest
            decodeManifest (encodeManifest manifest) @?= Right manifest
        ]

-- | The first step: bytes that aren't one JSON value in UTF-8.
malformedTests :: TestTree
malformedTests =
    testGroup
        "malformed JSON"
        [ refusesAsMalformed "refuses the golden manifest cut in half as malformed JSON" $ \golden ->
            pure (ByteString.take (ByteString.length golden `div` 2) golden)
        , refusesAsMalformed "refuses the golden manifest with a word in Latin-1 inside a string as malformed JSON" $
            replaceOnce "Gr\xC3\xB6\xC3\x9F" "Gr\xF6\xDF"
        ]

-- | A test that the reader refuses an edit of the golden manifest as malformed JSON, whatever the parser's message.
refusesAsMalformed :: String -> (ByteString -> IO ByteString) -> TestTree
refusesAsMalformed description edit =
    testCase description $ do
        variant <- edit =<< goldenBytes
        case decodeManifest variant of
            Left (MalformedJson _) -> pure ()
            result -> assertFailure ("expected MalformedJson with any message, but got " <> show result)

-- | The second step: a value that isn't an object whose member @schema@ is the number 1.
schemaTests :: TestTree
schemaTests =
    testGroup
        "schema"
        [ refusesGoldenEdit
            "refuses schema 2 as an unsupported schema with the number 2"
            (replaceOnce "\"schema\": 1," "\"schema\": 2,")
            (UnsupportedSchema (Just 2))
        , refusesGoldenEdit
            "refuses a manifest without the member schema as an unsupported schema without a number"
            (replaceOnce "  \"schema\": 1,\n" "")
            (UnsupportedSchema Nothing)
        , refusesGoldenEdit
            "refuses a schema that is the string \"1\" as an unsupported schema without a number"
            (replaceOnce "\"schema\": 1," "\"schema\": \"1\",")
            (UnsupportedSchema Nothing)
        , refusesGoldenEdit
            "refuses an array around the golden manifest as an unsupported schema without a number"
            (\golden -> pure ("[" <> golden <> "]"))
            (UnsupportedSchema Nothing)
        , refusesGoldenEdit
            "refuses schema 2 with an unknown status as an unsupported schema, because the schema comes first"
            (replaceOnce "\"schema\": 1," "\"schema\": 2," >=> replaceOnce "\"status\": \"instrumented\"" "\"status\": \"skipped\"")
            (UnsupportedSchema (Just 2))
        ]

-- | A test that the reader refuses an edit of the golden manifest with exactly this failure.
refusesGoldenEdit :: String -> (ByteString -> IO ByteString) -> ManifestDecodeFailure -> TestTree
refusesGoldenEdit description edit failure =
    testCase description $ do
        variant <- edit =<< goldenBytes
        decodeManifest variant @?= Left failure

-- | The bytes of the golden manifest that the plugin's encoder tests write.
goldenBytes :: IO ByteString
goldenBytes = readSharedContractFile "manifest.json"

-- | The manifest of a module after an internal error, whose detail holds characters that the encoder escapes and characters beyond ASCII.
internalErrorManifest :: IO Manifest
internalErrorManifest = do
    path <- valid (parseSourcePath "src/Layout/Broken.hs")
    pure
        Manifest
            { manifestPlugin = PluginIdentity{pluginVersion = "0", pluginBuild = digestOf "plugin sources"}
            , manifestSession = sessionDigest "session bytes"
            , manifestUnit = "layout-0.1.0.0-inplace"
            , manifestModule = "Layout.Broken"
            , manifestSource = SourceFile{sourceFilePath = path, sourceFileHash = digestOf "module Layout.Broken where\n"}
            , manifestOutcome = InternalError "source changed: \"src/Layout/Broken.hs\" \\ Größe\n\tat \ESC[1m‘Layout.Broken’\ESC[0m\NUL"
            }

valid :: (Show rejection) => Either rejection a -> IO a
valid = either (\rejection -> assertFailure ("a manifest fixture holds a rejected field: " <> show rejection)) pure
