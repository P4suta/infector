{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The decisions of the command that builds the release assets: both source archives and a CycloneDX bill of materials for each.
Each bill describes the closure that @cabal freeze@ resolves for the archive's library and executable, without tests or benchmarks.
The CLI's closure includes the plugin description that its archive bundles, because the CLI builds that plugin.
@syft@ describes the resolved freeze file, and these steps check that its bill matches the archive and every pin before the adapter writes it.
-}
module Infector.Policy.ReleaseAssets (
    ReleasePackage (..),
    ReleaseVersion,
    ReleaseStep (..),
    AssetFailure (..),
    parseReleaseVersion,
    releaseVersionText,
    packageName,
    archiveName,
    billName,
    projectPackageFiles,
    projectFile,
    sdistArguments,
    unpackArguments,
    freezeArguments,
    describeArguments,
    validateArguments,
    stepOutput,
    completeBill,
    releaseAssetsReport,
) where

import Data.Aeson (Value (Array, Object, String), decodeStrict, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (sort, (\\))
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Infector.Policy.Advisories (ToolRun (ToolEnded, ToolMissing))
import Infector.Policy.Report (Report (Report))
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.FilePath (takeDirectory, (<.>), (</>))

-- | The package of one source archive.
type ReleasePackage :: Type
data ReleasePackage
    = -- | The CLI and its library, whose archive bundles the plugin's sources.
      CliArchive
    | -- | The GHC plugin.
      PluginArchive
    deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The version in @version.txt@, which both archives carry.
type ReleaseVersion :: Type
newtype ReleaseVersion = ReleaseVersion Text
    deriving stock (Eq, Show)

-- | A step that runs a tool, named in a refusal.
type ReleaseStep :: Type
data ReleaseStep
    = -- | @cabal sdist@ builds both archives.
      SourceArchives
    | -- | @tar@ unpacks the archive.
      Unpacking ReleasePackage
    | -- | @cabal freeze@ resolves the archive's closure.
      Resolution ReleasePackage
    | -- | @syft@ describes the resolved freeze file.
      Description ReleasePackage
    | -- | @cyclonedx validate@ checks the written bill.
      Validation ReleasePackage
    deriving stock (Eq, Show)

-- | Why the command writes no complete set of assets.
type AssetFailure :: Type
data AssetFailure
    = -- | @version.txt@ holds this text instead of one line of dot-separated numbers.
      MalformedVersion Text
    | -- | The tool search path holds no executable for this step.
      MissingTool ReleaseStep
    | -- | The step's tool ended with this status.
      FailedTool ReleaseStep Int
    | -- | @cabal sdist@ wrote no archive at this path.
      MissingArchive FilePath
    | -- | The unpacked archive lacks this package description, such as the plugin that the CLI bundles.
      MissingPackageDescription ReleasePackage FilePath
    | -- | The resolved freeze file holds no pin.
      EmptyResolution ReleasePackage
    | -- | The description holds no bill with a named and versioned subject.
      UndecodableBill ReleasePackage
    | -- | The bill describes this name and version instead of the expected ones.
      MismatchedSubject ReleasePackage Text Text
    | -- | The bill lists packages of these names, empty for an unnamed one, without a version.
      UnversionedComponents ReleasePackage [Text]
    | -- | The bill lists these components, which no pin names.
      UnpinnedComponents ReleasePackage [(Text, Text)]
    | -- | The bill lists no component for these pins.
      UnlistedPins ReleasePackage [(Text, Text)]
    | -- | The closure lacks these packages that every shipped closure holds.
      MissingRequiredComponents ReleasePackage [Text]
    deriving stock (Eq, Show)

{- | Reads @version.txt@: one line of dot-separated numbers, with or without its line feed.
A tag name such as @v0.1.0@ is refused, since the tag adds the prefix.
-}
parseReleaseVersion :: ByteString -> Either AssetFailure ReleaseVersion
parseReleaseVersion bytes = case Text.lines text of
    [line] | not (Text.null line) && all numeric (Text.splitOn "." line) -> Right (ReleaseVersion line)
    _ -> Left (MalformedVersion text)
  where
    text :: Text
    text = decodeUtf8Lenient bytes

    numeric :: Text -> Bool
    numeric component = not (Text.null component) && Text.all isDigit component

-- | The version as the archives spell it.
releaseVersionText :: ReleaseVersion -> Text
releaseVersionText (ReleaseVersion version) = version

-- | The package's name on Hackage.
packageName :: ReleasePackage -> Text
packageName CliArchive = "infector"
packageName PluginArchive = "infector-plugin"

-- | The directory name of the package at the version, which its archive unpacks into.
packageIdentifier :: ReleaseVersion -> ReleasePackage -> FilePath
packageIdentifier version package = Text.unpack (packageName package <> "-" <> releaseVersionText version)

-- | The file name of the package's source archive.
archiveName :: ReleaseVersion -> ReleasePackage -> FilePath
archiveName version package = packageIdentifier version package <.> "tar.gz"

-- | The file name of the package's bill of materials.
billName :: ReleaseVersion -> ReleasePackage -> FilePath
billName version package = packageIdentifier version package <.> "cdx.json"

-- | The package descriptions that the resolution of an archive needs, relative to the directory that the archive unpacks into.
projectPackageFiles :: ReleaseVersion -> ReleasePackage -> [FilePath]
projectPackageFiles version package = case package of
    CliArchive -> [identifier </> "infector.cabal", identifier </> "plugin" </> "infector-plugin.cabal"]
    PluginArchive -> [identifier </> "infector-plugin.cabal"]
  where
    identifier :: FilePath
    identifier = packageIdentifier version package

-- | The project that resolves an unpacked archive with the pins of the repository's freeze file at this absolute path.
projectFile :: FilePath -> ReleaseVersion -> ReleasePackage -> Text
projectFile freeze version package =
    Text.unlines (["packages:"] <> map (("  " <>) . Text.pack . takeDirectory) (projectPackageFiles version package) <> ["import: " <> Text.pack freeze])

-- | The arguments of @cabal@ that build both archives into this directory.
sdistArguments :: FilePath -> [String]
sdistArguments directory = ["sdist", "infector", "infector-plugin", "--output-directory=" <> directory]

-- | The arguments of @tar@ that unpack this archive into this directory.
unpackArguments :: FilePath -> FilePath -> [String]
unpackArguments archive directory = ["-xzf", archive, "-C", directory]

-- | The arguments of @cabal@ that resolve the shipped components of the project in the current directory.
freezeArguments :: [String]
freezeArguments = ["freeze", "--disable-tests", "--disable-benchmarks"]

-- | The arguments of @syft@ that describe this resolved freeze file with the Haskell cataloger alone, as the package at the version, into this file.
describeArguments :: ReleaseVersion -> ReleasePackage -> FilePath -> FilePath -> [String]
describeArguments version package freeze output =
    [ "scan"
    , "file:" <> freeze
    , "--select-catalogers"
    , "haskell"
    , "--source-name"
    , Text.unpack (packageName package)
    , "--source-version"
    , Text.unpack (releaseVersionText version)
    , "--quiet"
    , "--output"
    , "cyclonedx-json=" <> output
    ]

-- | The arguments of @cyclonedx@ that validate this bill.
validateArguments :: FilePath -> [String]
validateArguments bill = ["validate", "--input-file", bill, "--input-format", "json", "--fail-on-errors"]

-- | The standard output of a step's tool that ended with status 0, or the refusal of a missing or failing tool.
stepOutput :: ReleaseStep -> ToolRun -> Either AssetFailure ByteString
stepOutput step ToolMissing = Left (MissingTool step)
stepOutput step (ToolEnded (ExitFailure status) _) = Left (FailedTool step status)
stepOutput _ (ToolEnded ExitSuccess output) = Right output

{- | Checks a bill that @syft@ wrote against the archive and the pins of its resolution, and completes it.
The bill must describe the package at the version and list exactly one named and versioned package for each pin, among them @base@ and @ghc@.
The completed bill drops the entry for the scanned freeze file, which no archive ships.
It gives the subject its type and Hackage package URL, and the CLI's bill lists the plugin that its archive bundles.
-}
completeBill :: ReleaseVersion -> ReleasePackage -> [(Text, Text)] -> ByteString -> Either AssetFailure Value
completeBill version package pins bytes = do
    members <- maybe (Left (UndecodableBill package)) Right (decodeStrict bytes >>= objectMembers)
    (name, described) <- maybe (Left (UndecodableBill package)) Right (subjectOf members)
    entries <- maybe (Left (UndecodableBill package)) Right (componentObjects members)
    let expected = packageName package <> " " <> releaseVersionText version
        found = name <> " " <> described
    refuseWhen (found /= expected) (MismatchedSubject package expected found)
    refuseWhen (null pins) (EmptyResolution package)
    let packages = filter ((/= Just "file") . textMember "type") entries
        unversioned = [fromMaybe "" (textMember "name" entry) | entry <- packages, isNothing (identity entry)]
        listed = mapMaybe identity packages
        unpinned = sort (listed \\ pins)
        unlisted = sort (pins \\ listed)
        missing = filter (`notElem` map fst listed) requiredComponents
    refuseWhen (not (null unversioned)) (UnversionedComponents package unversioned)
    refuseWhen (not (null unpinned)) (UnpinnedComponents package unpinned)
    refuseWhen (not (null unlisted)) (UnlistedPins package unlisted)
    refuseWhen (not (null missing)) (MissingRequiredComponents package missing)
    let completed = map Object packages <> [bundledPlugin | package == CliArchive]
    pure (Object (KeyMap.insert "components" (toJSON completed) (adjustMember completeMetadata "metadata" members)))
  where
    refuseWhen :: Bool -> AssetFailure -> Either AssetFailure ()
    refuseWhen condition failure = if condition then Left failure else Right ()

    identity :: KeyMap.KeyMap Value -> Maybe (Text, Text)
    identity entry = (,) <$> textMember "name" entry <*> textMember "version" entry

    completeMetadata :: Value -> Value
    completeMetadata = editObject (adjustMember (editObject completeSubject) "component")

    completeSubject :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
    completeSubject = KeyMap.insert "type" (String (subjectType package)) . KeyMap.insert "purl" (String (packageUrl (packageName package)))

    bundledPlugin :: Value
    bundledPlugin =
        object
            [ "type" .= ("library" :: Text)
            , "name" .= packageName PluginArchive
            , "version" .= releaseVersionText version
            , "purl" .= packageUrl (packageName PluginArchive)
            , "bom-ref" .= packageUrl (packageName PluginArchive)
            ]

    packageUrl :: Text -> Text
    packageUrl name = "pkg:hackage/" <> name <> "@" <> releaseVersionText version

-- | The packages that every shipped closure holds: the base library, and the compiler library that the plugin links.
requiredComponents :: [Text]
requiredComponents = ["base", "ghc"]

-- | The CycloneDX type of the bill's subject.
subjectType :: ReleasePackage -> Text
subjectType CliArchive = "application"
subjectType PluginArchive = "library"

objectMembers :: Value -> Maybe (KeyMap.KeyMap Value)
objectMembers (Object members) = Just members
objectMembers _ = Nothing

-- | The name and version of the bill's subject.
subjectOf :: KeyMap.KeyMap Value -> Maybe (Text, Text)
subjectOf members = do
    component <- KeyMap.lookup "metadata" members >>= objectMembers >>= KeyMap.lookup "component" >>= objectMembers
    (,) <$> textMember "name" component <*> textMember "version" component

-- | The listed components, none for a bill without the member, or nothing for a member that isn't an array of objects.
componentObjects :: KeyMap.KeyMap Value -> Maybe [KeyMap.KeyMap Value]
componentObjects members = case KeyMap.lookup "components" members of
    Nothing -> Just []
    Just (Array values) -> traverse objectMembers (toList values)
    Just _ -> Nothing

textMember :: Key -> KeyMap.KeyMap Value -> Maybe Text
textMember key members = case KeyMap.lookup key members of
    Just (String text) -> Just text
    _ -> Nothing

editObject :: (KeyMap.KeyMap Value -> KeyMap.KeyMap Value) -> Value -> Value
editObject edit (Object members) = Object (edit members)
editObject _ value = value

-- | Applies the function to the member of this key, if there is one.
adjustMember :: (Value -> Value) -> Key -> KeyMap.KeyMap Value -> KeyMap.KeyMap Value
adjustMember edit key = KeyMap.mapWithKey (\member value -> if member == key then edit value else value)

-- | The written assets, one per line, or the refusal on standard error with status 1.
releaseAssetsReport :: Either AssetFailure [FilePath] -> Report
releaseAssetsReport (Right written) = Report (Text.unlines (map Text.pack written)) "" ExitSuccess
releaseAssetsReport (Left failure) = Report "" ("release-assets: " <> explain failure <> "\n") (ExitFailure 1)
  where
    explain :: AssetFailure -> Text
    explain (MalformedVersion text) = "version.txt must hold one line of dot-separated numbers, not " <> Text.pack (show text)
    explain (MissingTool step) = "the tool search path holds no " <> stepTool step
    explain (FailedTool step status) = stepTool step <> " " <> stepAction step <> " ended with status " <> Text.pack (show status)
    explain (MissingArchive path) = "cabal sdist wrote no " <> Text.pack path
    explain (MissingPackageDescription package path) = "the archive of " <> packageName package <> " lacks " <> Text.pack path
    explain (EmptyResolution package) = "the resolution of " <> packageName package <> " pinned no package"
    explain (UndecodableBill package) = "syft wrote no bill of materials with a named subject for " <> packageName package
    explain (MismatchedSubject package expected found) = "the bill of materials for " <> packageName package <> " describes " <> found <> " instead of " <> expected
    explain (UnversionedComponents package names) = "the bill of materials for " <> packageName package <> " lists packages without a version: " <> Text.intercalate ", " (map (\name -> if Text.null name then "an unnamed package" else name) names)
    explain (UnpinnedComponents package components) = "the bill of materials for " <> packageName package <> " lists components that no pin names: " <> pairs components
    explain (UnlistedPins package pins) = "the bill of materials for " <> packageName package <> " lists no component for the pin " <> pairs pins
    explain (MissingRequiredComponents package names) = "the closure of " <> packageName package <> " lacks " <> Text.intercalate ", " names

    pairs :: [(Text, Text)] -> Text
    pairs = Text.intercalate ", " . map (\(name, version) -> name <> " " <> version)

    stepTool :: ReleaseStep -> Text
    stepTool SourceArchives = "cabal"
    stepTool (Unpacking _) = "tar"
    stepTool (Resolution _) = "cabal"
    stepTool (Description _) = "syft"
    stepTool (Validation _) = "cyclonedx"

    stepAction :: ReleaseStep -> Text
    stepAction SourceArchives = "sdist"
    stepAction (Unpacking package) = "for the archive of " <> packageName package
    stepAction (Resolution package) = "freeze for " <> packageName package
    stepAction (Description package) = "scan for " <> packageName package
    stepAction (Validation package) = "validate for " <> packageName package
