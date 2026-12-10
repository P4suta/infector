{-# LANGUAGE OverloadedStrings #-}

{- | The release assets command's decisions over the recorded bill below @policy/fixtures/release-assets@.
@syft@ 1.57.2 wrote @bill.cdx.json@ from the fixture's freeze file with @--select-catalogers haskell --source-name infector --source-version 0.1.0@.
-}
module ReleaseAssetsTests (releaseAssetsTests) where

import Data.Aeson (Value (Array, Object, String), decodeStrict, encode, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as Lazy
import Data.Foldable (toList)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Harness (locateEnvironment)
import Infector.Policy.Advisories (ToolRun (ToolEnded, ToolMissing), freezeConstraints, freezePins)
import Infector.Policy.Gate (Environment (repositoryRoot))
import Infector.Policy.ReleaseAssets (
    AssetFailure (
        EmptyResolution,
        FailedTool,
        MalformedVersion,
        MismatchedSubject,
        MissingArchive,
        MissingPackageDescription,
        MissingRequiredComponents,
        MissingTool,
        UndecodableBill,
        UnlistedPins,
        UnpinnedComponents,
        UnversionedComponents
    ),
    ReleasePackage (CliArchive, PluginArchive),
    ReleaseStep (Description, Resolution, SourceArchives, Unpacking, Validation),
    ReleaseVersion,
    archiveName,
    billName,
    completeBill,
    describeArguments,
    freezeArguments,
    parseReleaseVersion,
    projectFile,
    projectPackageFiles,
    releaseAssetsReport,
    sdistArguments,
    stepOutput,
    unpackArguments,
    validateArguments,
 )
import Infector.Policy.Report (Report (Report, reportStandardError))
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

releaseAssetsTests :: TestTree
releaseAssetsTests = testGroup "release assets" [versionTests, layoutTests, constraintTests, billTests, refusalTests, reportTests]

-- | A fixture of the release assets command by its name below @policy/fixtures/release-assets@.
releaseFixture :: FilePath -> IO ByteString
releaseFixture name = do
    environment <- locateEnvironment
    ByteString.readFile (repositoryRoot environment </> "policy" </> "fixtures" </> "release-assets" </> name)

-- | The version of the recorded bill.
version :: Text
version = "0.1.0"

versionTests :: TestTree
versionTests =
    testGroup
        "version"
        [ testCase "reads the one line of version.txt with and without its line feed" $
            map (fmap archiveFor . parseReleaseVersion) ["0.1.0\n", "0.1.0"] @?= [Right "infector-0.1.0.tar.gz", Right "infector-0.1.0.tar.gz"]
        , testCase "refuses an empty file, a second line, a tag name, and an empty component" $
            map parseReleaseVersion ["", "0.1.0\n0.2.0\n", "v0.1.0\n", "0..1\n", "0.1.\n"]
                @?= map (Left . MalformedVersion) ["", "0.1.0\n0.2.0\n", "v0.1.0\n", "0..1\n", "0.1.\n"]
        ]
  where
    archiveFor :: ReleaseVersion -> FilePath
    archiveFor release = archiveName release CliArchive

layoutTests :: TestTree
layoutTests =
    testGroup
        "layout"
        [ testCase "names both archives and both bills after the package and the version" $
            withVersion (\release -> [f release package | f <- [archiveName, billName], package <- [CliArchive, PluginArchive]])
                @?= Right ["infector-0.1.0.tar.gz", "infector-plugin-0.1.0.tar.gz", "infector-0.1.0.cdx.json", "infector-plugin-0.1.0.cdx.json"]
        , testCase "resolves the CLI with the plugin description that its archive bundles" $
            withVersion (\release -> map (projectPackageFiles release) [CliArchive, PluginArchive])
                @?= Right [["infector-0.1.0/infector.cabal", "infector-0.1.0/plugin/infector-plugin.cabal"], ["infector-plugin-0.1.0/infector-plugin.cabal"]]
        , testCase "imports the repository's freeze file into each project" $
            withVersion (\release -> map (projectFile "/work/cabal.project.freeze" release) [CliArchive, PluginArchive])
                @?= Right
                    [ "packages:\n  infector-0.1.0\n  infector-0.1.0/plugin\nimport: /work/cabal.project.freeze\n"
                    , "packages:\n  infector-plugin-0.1.0\nimport: /work/cabal.project.freeze\n"
                    ]
        , testCase "builds both archives into the output directory" $
            sdistArguments "/out" @?= ["sdist", "infector", "infector-plugin", "--output-directory=/out"]
        , testCase "unpacks an archive into the scratch directory and resolves only the shipped components" $
            (unpackArguments "/out/infector-0.1.0.tar.gz" "/tmp/scratch", freezeArguments)
                @?= (["-xzf", "/out/infector-0.1.0.tar.gz", "-C", "/tmp/scratch"], ["freeze", "--disable-tests", "--disable-benchmarks"])
        , testCase "describes only the resolved freeze file with the Haskell cataloger, the package's name, and the version" $
            withVersion (\release -> describeArguments release PluginArchive "/tmp/cabal.project.freeze" "/tmp/bill.json")
                @?= Right ["scan", "file:/tmp/cabal.project.freeze", "--select-catalogers", "haskell", "--source-name", "infector-plugin", "--source-version", "0.1.0", "--quiet", "--output", "cyclonedx-json=/tmp/bill.json"]
        , testCase "validates a bill as JSON and fails on any error" $
            validateArguments "/out/infector-0.1.0.cdx.json" @?= ["validate", "--input-file", "/out/infector-0.1.0.cdx.json", "--input-format", "json", "--fail-on-errors"]
        ]
  where
    withVersion :: (ReleaseVersion -> a) -> Either AssetFailure a
    withVersion f = f <$> parseReleaseVersion "0.1.0\n"

constraintTests :: TestTree
constraintTests =
    testGroup
        "constraints"
        [ testCase "reads every pin of the freeze file without its flags and its separators" $ do
            freeze <- releaseFixture "cabal.project.freeze"
            (freezeConstraints freeze, freezePins freeze) @?= (pins, 4)
        ]

-- | The pins of the fixture's freeze file.
pins :: [(Text, Text)]
pins = [("aeson", "2.3.3.0"), ("base", "4.22.1.0"), ("ghc", "9.14.2"), ("ghc-boot", "9.14.2")]

billTests :: TestTree
billTests =
    testGroup
        "bill"
        [ testCase "describes the CLI as an application and adds the plugin that its archive bundles" $ do
            bill <- completed CliArchive pins =<< releaseFixture "bill.cdx.json"
            (subject bill, componentNames bill)
                @?= ( ["application", "infector", "0.1.0", "pkg:hackage/infector@0.1.0"]
                    , [("aeson", "2.3.3.0"), ("base", "4.22.1.0"), ("ghc", "9.14.2"), ("ghc-boot", "9.14.2"), ("infector-plugin", "0.1.0")]
                    )
        , testCase "gives the bundled plugin a Hackage package URL" $ do
            bill <- completed CliArchive pins =<< releaseFixture "bill.cdx.json"
            filter ((== Just "infector-plugin") . textAt ["name"]) (components bill)
                @?= [object ["type" .= ("library" :: Text), "name" .= ("infector-plugin" :: Text), "version" .= version, "purl" .= ("pkg:hackage/infector-plugin@0.1.0" :: Text), "bom-ref" .= ("pkg:hackage/infector-plugin@0.1.0" :: Text)]]
        , testCase "describes the plugin as a library and adds no component" $ do
            recorded <- renamed "infector-plugin" <$> releaseFixture "bill.cdx.json"
            bill <- completed PluginArchive pins recorded
            (subject bill, components bill) @?= (["library", "infector-plugin", "0.1.0", "pkg:hackage/infector-plugin@0.1.0"], recordedPackages recorded)
        , testCase "keeps the recorded packages and the tool that described them, and drops the scanned freeze file" $ do
            recorded <- releaseFixture "bill.cdx.json"
            bill <- completed CliArchive pins recorded
            let listed = maybe [] components (decodeStrict recorded)
            ( map (textAt ["type"]) listed
                , take 4 (components bill)
                , length (components bill)
                , valueAt ["metadata", "tools"] bill
                )
                @?= (map Just ["library", "library", "library", "library", "file"], take 4 listed, 5, valueAt ["metadata", "tools"] =<< decodeStrict recorded)
        ]
  where
    recordedPackages :: ByteString -> [Value]
    recordedPackages = filter ((/= Just "file") . textAt ["type"]) . maybe [] components . decodeStrict

refusalTests :: TestTree
refusalTests =
    testGroup
        "refusals"
        [ testCase "refuses a bill of another package or another version" $ do
            recorded <- releaseFixture "bill.cdx.json"
            [refusal PluginArchive pins recorded, refusal CliArchive pins (versioned "0.2.0" recorded)]
                @?= [ Just (MismatchedSubject PluginArchive "infector-plugin 0.1.0" "infector 0.1.0")
                    , Just (MismatchedSubject CliArchive "infector 0.1.0" "infector 0.2.0")
                    ]
        , testCase "refuses an empty resolution before comparing components" $ do
            recorded <- releaseFixture "bill.cdx.json"
            refusal CliArchive [] recorded @?= Just (EmptyResolution CliArchive)
        , testCase "refuses a component that no pin names and a pin that no component lists" $ do
            recorded <- releaseFixture "bill.cdx.json"
            [refusal CliArchive (drop 1 pins) recorded, refusal CliArchive (pins <> [("text", "2.1.3")]) recorded, refusal CliArchive (("aeson", "2.3.2.0") : drop 1 pins) recorded]
                @?= [ Just (UnpinnedComponents CliArchive [("aeson", "2.3.3.0")])
                    , Just (UnlistedPins CliArchive [("text", "2.1.3")])
                    , Just (UnpinnedComponents CliArchive [("aeson", "2.3.3.0")])
                    ]
        , testCase "refuses a closure without base or the compiler library" $ do
            recorded <- releaseFixture "bill.cdx.json"
            let withoutCompiler = filter ((`notElem` ["ghc", "ghc-boot"]) . fst) pins
            refusal CliArchive withoutCompiler (without ["ghc", "ghc-boot"] recorded) @?= Just (MissingRequiredComponents CliArchive ["ghc"])
        , testCase "refuses a package without a version, named or not, before comparing pins" $ do
            recorded <- releaseFixture "bill.cdx.json"
            map
                (\entry -> refusal CliArchive pins (withComponent entry recorded))
                [object ["type" .= ("library" :: Text), "name" .= ("zlib" :: Text)], object ["type" .= ("library" :: Text), "version" .= ("1.3" :: Text)]]
                @?= [Just (UnversionedComponents CliArchive ["zlib"]), Just (UnversionedComponents CliArchive [""])]
        , testCase "refuses bytes that hold no bill, and components that aren't an array of objects" $ do
            recorded <- releaseFixture "bill.cdx.json"
            map (refusal CliArchive pins) ["", "[]", "{\"metadata\":{}}", withComponents (String "aeson") recorded, withComponents (toJSON [String "aeson"]) recorded]
                @?= replicate 5 (Just (UndecodableBill CliArchive))
        , testCase "takes the output of a tool that ended with status 0 and refuses a missing or failing tool" $
            [stepOutput SourceArchives (ToolEnded ExitSuccess "out"), stepOutput (Description CliArchive) ToolMissing, stepOutput (Validation PluginArchive) (ToolEnded (ExitFailure 2) "")]
                @?= [Right "out", Left (MissingTool (Description CliArchive)), Left (FailedTool (Validation PluginArchive) 2)]
        ]

reportTests :: TestTree
reportTests =
    testGroup
        "report"
        [ testCase "lists the written assets and exits with status 0" $
            releaseAssetsReport (Right ["/out/infector-0.1.0.tar.gz", "/out/infector-0.1.0.cdx.json"])
                @?= Report "/out/infector-0.1.0.tar.gz\n/out/infector-0.1.0.cdx.json\n" "" ExitSuccess
        , testCase "explains a refusal on standard error and exits with status 1" $
            releaseAssetsReport (Left (UnlistedPins CliArchive [("text", "2.1.3")]))
                @?= Report "" "release-assets: the bill of materials for infector lists no component for the pin text 2.1.3\n" (ExitFailure 1)
        , testCase "names the archive, the description, the tool, and the step of each refusal" $
            map
                (reportStandardError . releaseAssetsReport . Left)
                [ MalformedVersion "v0.1.0\n"
                , MissingArchive "/out/infector-0.1.0.tar.gz"
                , MissingPackageDescription CliArchive "infector-0.1.0/plugin/infector-plugin.cabal"
                , MissingTool (Validation CliArchive)
                , FailedTool (Unpacking PluginArchive) 2
                , FailedTool (Resolution CliArchive) 1
                , FailedTool SourceArchives 1
                , UnversionedComponents PluginArchive ["zlib", ""]
                ]
                @?= [ "release-assets: version.txt must hold one line of dot-separated numbers, not \"v0.1.0\\n\"\n"
                    , "release-assets: cabal sdist wrote no /out/infector-0.1.0.tar.gz\n"
                    , "release-assets: the archive of infector lacks infector-0.1.0/plugin/infector-plugin.cabal\n"
                    , "release-assets: the tool search path holds no cyclonedx\n"
                    , "release-assets: tar for the archive of infector-plugin ended with status 2\n"
                    , "release-assets: cabal freeze for infector ended with status 1\n"
                    , "release-assets: cabal sdist ended with status 1\n"
                    , "release-assets: the bill of materials for infector-plugin lists packages without a version: zlib, an unnamed package\n"
                    ]
        ]

-- | The completed bill, or a failed assertion for a refusal.
completed :: ReleasePackage -> [(Text, Text)] -> ByteString -> IO Value
completed package resolved bytes = case parseReleaseVersion "0.1.0" >>= \release -> completeBill release package resolved bytes of
    Right bill -> pure bill
    Left failure -> assertFailure ("expected a bill, got " <> show failure)

-- | The refusal of a bill, or nothing for an accepted one.
refusal :: ReleasePackage -> [(Text, Text)] -> ByteString -> Maybe AssetFailure
refusal package resolved bytes = either Just (const Nothing) (parseReleaseVersion "0.1.0" >>= \release -> completeBill release package resolved bytes)

-- | The type, name, version, and package URL of the bill's subject.
subject :: Value -> [Text]
subject bill = mapMaybe (\key -> textAt ["metadata", "component", key] bill) ["type", "name", "version", "purl"]

-- | The name and version of each component.
componentNames :: Value -> [(Text, Text)]
componentNames = mapMaybe (\component -> (,) <$> textAt ["name"] component <*> textAt ["version"] component) . components

components :: Value -> [Value]
components bill = case valueAt ["components"] bill of
    Just (Array values) -> toList values
    _ -> []

valueAt :: [Key] -> Value -> Maybe Value
valueAt [] value = Just value
valueAt (key : rest) (Object members) = KeyMap.lookup key members >>= valueAt rest
valueAt _ _ = Nothing

textAt :: [Key] -> Value -> Maybe Text
textAt path value = case valueAt path value of
    Just (String text) -> Just text
    _ -> Nothing

-- | The recorded bill with its subject renamed.
renamed :: Text -> ByteString -> ByteString
renamed = editSubject "name"

-- | The recorded bill with its subject at another version.
versioned :: Text -> ByteString -> ByteString
versioned = editSubject "version"

editSubject :: Key -> Text -> ByteString -> ByteString
editSubject key text = editBill $ \members -> adjustMember (editObject (adjustMember (editObject (KeyMap.insert key (String text))) "component")) "metadata" members

-- | The recorded bill with this component after the recorded ones.
withComponent :: Value -> ByteString -> ByteString
withComponent entry = editBill (adjustMember append "components")
  where
    append :: Value -> Value
    append (Array values) = toJSON (toList values <> [entry])
    append value = value

-- | The recorded bill with this value in place of its components.
withComponents :: Value -> ByteString -> ByteString
withComponents value = editBill (KeyMap.insert "components" value)

-- | The recorded bill without the components of these names.
without :: [Text] -> ByteString -> ByteString
without names = editBill (adjustMember keep "components")
  where
    keep :: Value -> Value
    keep (Array values) = toJSON (filter (maybe True (`notElem` names) . textAt ["name"]) (toList values))
    keep value = value

editBill :: (KeyMap.KeyMap Value -> KeyMap.KeyMap Value) -> ByteString -> ByteString
editBill edit bytes = case decodeStrict bytes of
    Just (Object members) -> Lazy.toStrict (encode (Object (edit members)))
    _ -> bytes

editObject :: (KeyMap.KeyMap Value -> KeyMap.KeyMap Value) -> Value -> Value
editObject edit (Object members) = Object (edit members)
editObject _ value = value

adjustMember :: (Value -> Value) -> Key -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
adjustMember edit key = KeyMap.mapWithKey (\member value -> if member == key then edit value else value)
