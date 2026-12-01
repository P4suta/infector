{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The project's test suites in two lists: the fast suites, and the slow suites.
The rule of this module puts every test suite of the project's packages in exactly one of them.
The developer command runs each list, so a suite outside both lists would run nowhere, and a suite in both would run twice.
-}
module Infector.Policy.Suites (
    SuiteTarget (..),
    renderSuiteTarget,
    fastSuites,
    slowSuites,
    SuiteList (..),
    SuiteListFinding (..),
    suiteListFindings,
    renderSuiteListFinding,
    unnamedDescriptions,
    suiteListDiagnostic,
    ProjectFileFinding (..),
    projectPackageDirectories,
    renderProjectFileFinding,
    localImports,
    projectFileFindings,
    projectPackages,
) where

import Data.ByteString (ByteString)
import Data.Char (isSpace)
import Data.Either (fromLeft, partitionEithers)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (group, nub, sort)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Distribution.Fields (Field (Field, Section), FieldLine (FieldLine), Name (Name), readFields)
import Distribution.PackageDescription (condTestSuites, package, packageDescription, pkgName, unPackageName, unUnqualComponentName)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Distribution.Parsec (PError (PError), Position (Position))
import Infector.Policy.Gate (Diagnostic (Diagnostic), ProjectFiles (ProjectFiles), ProjectPackage (ProjectPackage), ProjectPackages (ProjectPackages, namedPackages))
import System.FilePath (dropTrailingPathSeparator, makeRelative, normalise, takeDirectory, (</>))
import Text.Parsec.Error (ParseError, errorMessages, errorPos, showErrorMessages)
import Text.Parsec.Pos (sourceColumn, sourceLine)

-- | A test suite as a Cabal target: the name of its package and the name of its @test-suite@ stanza.
type SuiteTarget :: Type
data SuiteTarget = SuiteTarget
    { suitePackage :: Text
    , suiteName :: Text
    }
    deriving stock (Eq, Ord, Show)

-- | The target as Cabal's command line names it, such as @infector:test:infector-test@.
renderSuiteTarget :: SuiteTarget -> Text
renderSuiteTarget target = suitePackage target <> ":test:" <> suiteName target

{- | The fast suites, which run in seconds to a minute each and gate every commit.
They're the policy suite @gates@, the plugin's pure suite and its compile suite, and the fast suite and the contract suite of @infector@.
-}
fastSuites :: [SuiteTarget]
fastSuites =
    [ SuiteTarget "infector-policy" "gates"
    , SuiteTarget "infector-plugin" "infector-plugin-test"
    , SuiteTarget "infector-plugin" "infector-plugin-compile-test"
    , SuiteTarget "infector" "infector-test"
    , SuiteTarget "infector" "infector-contract-test"
    ]

-- | The slow suites, which build projects with the real cabal: the end-to-end policy suite and the acceptance suite of @infector@.
slowSuites :: [SuiteTarget]
slowSuites =
    [ SuiteTarget "infector-policy" "gates-e2e"
    , SuiteTarget "infector" "infector-e2e"
    ]

-- | One of the two lists of suites.
type SuiteList :: Type
data SuiteList = FastSuites | SlowSuites
    deriving stock (Eq, Ord, Show)

-- | A way in which the two lists and the project's test suites fail to match.
type SuiteListFinding :: Type
data SuiteListFinding
    = -- | The package directory at this path holds no package description.
      PackageWithoutDescription FilePath
    | -- | The package directory at this path holds these package descriptions, more than one, in ascending order.
      PackageWithDescriptions FilePath [FilePath]
    | -- | Cabal-syntax can't read the package description at this path, with the line, the column, and the message of its first error.
      UnreadableDescription FilePath Int Int Text
    | -- | The project's directory holds the package description at this path, but the project file names no package directory that holds it directly.
      UnnamedDescription FilePath
    | -- | The description at this path has a @test-suite@ stanza whose target is in neither list.
      UnlistedSuite FilePath SuiteTarget
    | -- | The description at this path has a @test-suite@ stanza whose target is in both lists.
      DoublyListedSuite FilePath SuiteTarget
    | -- | The list names this target more than once.
      RepeatedSuite SuiteList SuiteTarget
    | -- | The list names this target, which no package of the project has, either because no package has that name or because the package has no such stanza.
      MissingSuite SuiteList SuiteTarget
    | -- | The list names no target at all.
      EmptySuiteList SuiteList
    deriving stock (Eq, Ord, Show)

{- | Every way in which the fast and the slow suites fail to partition the test suites of the project's packages, in any order.

Each package directory must hold exactly one package description, which Cabal-syntax reads, and a directory with none or with more than one gives that finding alone and no suite.
A suite's target pairs the package's name from its description with the name of each @test-suite@ stanza.
Each target must be in exactly one list, and a list may name it only once.
Each target that a list names must be a @test-suite@ stanza of a project's package with that name.
The same suite name in another package doesn't count.
Neither list may be empty.
A description that Cabal-syntax can't read gives that finding alone for its package, and no finding of a missing suite for a target that it might hold.
-}
suiteListFindings :: [SuiteTarget] -> [SuiteTarget] -> [ProjectPackage] -> [SuiteListFinding]
suiteListFindings fast slow packages =
    unreadable
        <> [finding | (path, _, targets) <- readable, target <- targets, finding <- placement path target]
        <> listFindings FastSuites fast
        <> listFindings SlowSuites slow
  where
    unreadable :: [SuiteListFinding]
    readable :: [(FilePath, Text, [SuiteTarget])]
    (unreadable, readable) = partitionEithers (map packageSuites packages)

    known :: [SuiteTarget]
    known = [target | (_, _, targets) <- readable, target <- targets]

    -- A target whose package no readable description names might lie in a description that Cabal-syntax can't read.
    mightBeUnread :: SuiteTarget -> Bool
    mightBeUnread target = not (null [() | UnreadableDescription{} <- unreadable]) && suitePackage target `notElem` [name | (_, name, _) <- readable]

    placement :: FilePath -> SuiteTarget -> [SuiteListFinding]
    placement path target = case (target `elem` fast, target `elem` slow) of
        (False, False) -> [UnlistedSuite path target]
        (True, True) -> [DoublyListedSuite path target]
        _ -> []

    listFindings :: SuiteList -> [SuiteTarget] -> [SuiteListFinding]
    listFindings list targets
        | null targets = [EmptySuiteList list]
        | otherwise =
            [RepeatedSuite list target | target : _ : _ <- group (sort targets)]
                <> [MissingSuite list target | target <- nub targets, target `notElem` known, not (mightBeUnread target)]

{- | The finding of a package directory without exactly one readable description, or the description's path, its package's name, and its suites' targets.
The directory's descriptions come in ascending order of their paths.
-}
packageSuites :: ProjectPackage -> Either SuiteListFinding (FilePath, Text, [SuiteTarget])
packageSuites (ProjectPackage directory descriptions) = case descriptions of
    [] -> Left (PackageWithoutDescription directory)
    [(path, bytes)] -> case snd (runParseResult (parseGenericPackageDescription bytes)) of
        Left (_, PError (Position line column) message :| _) -> Left (UnreadableDescription path line column (oneLine (Text.pack message)))
        Right description ->
            let name :: Text
                name = Text.pack (unPackageName (pkgName (package (packageDescription description))))
             in Right (path, name, [SuiteTarget name (Text.pack (unUnqualComponentName suite)) | (suite, _) <- condTestSuites description])
    several -> Left (PackageWithDescriptions directory (map fst several))

{- | One line that names what the finding concerns: the path of the directory or the description, the list, and the target as Cabal names it.
The two lists are the fast suites and the slow suites.
-}
renderSuiteListFinding :: SuiteListFinding -> Text
renderSuiteListFinding finding = case finding of
    PackageWithoutDescription directory -> Text.pack directory <> " holds no package description"
    PackageWithDescriptions directory paths -> Text.pack directory <> " holds more than one package description: " <> Text.intercalate ", " (map Text.pack paths)
    UnreadableDescription path line column message ->
        Text.pack path <> ": Cabal-syntax can't read the description at line " <> number line <> ", column " <> number column <> ": " <> message
    UnlistedSuite path target -> Text.pack path <> ": the test suite " <> renderSuiteTarget target <> " is in neither the fast nor the slow suites"
    DoublyListedSuite path target -> Text.pack path <> ": the test suite " <> renderSuiteTarget target <> " is in both the fast and the slow suites"
    RepeatedSuite list target -> "the " <> listName list <> " suites name " <> renderSuiteTarget target <> " more than once"
    MissingSuite list target -> "the " <> listName list <> " suites name " <> renderSuiteTarget target <> ", which no package of the project has"
    EmptySuiteList list -> "the " <> listName list <> " suites name no suite"
    UnnamedDescription path -> Text.pack path <> ": the project holds this package description, but its project file names no package directory that holds it"
  where
    listName :: SuiteList -> Text
    listName list = case list of
        FastSuites -> "fast"
        SlowSuites -> "slow"

-- | A line or column number in decimal.
number :: Int -> Text
number = Text.pack . show

{- | Every package description that the project's directory holds but the project file doesn't name, in ascending order.
A description counts as named when it lies directly in a package directory that the project file names.
The predicate exempts a path relative to the project's directory, such as a path below a fixture root, whose descriptions belong to test inputs.
A file named @cabal.project.local@ is no package description, so the rule never reads it.
-}
unnamedDescriptions :: (FilePath -> Bool) -> ProjectPackages -> [SuiteListFinding]
unnamedDescriptions exempt (ProjectPackages directory named held) =
    [ UnnamedDescription path
    | path <- held
    , not (exempt (makeRelative (normalise directory) (normalise path)))
    , comparable (takeDirectory (normalise path)) `notElem` [comparable packageDirectory | ProjectPackage packageDirectory _ <- named]
    ]
  where
    -- A directory's path in one spelling, so that two spellings of one directory compare equal.
    comparable :: FilePath -> FilePath
    comparable = dropTrailingPathSeparator . normalise

{- | The diagnostic of a project whose test suites the two lists don't partition, or that holds a package description outside its packages, or nothing.
It has one line for each finding, and the predicate exempts the paths that 'unnamedDescriptions' leaves out.
-}
suiteListDiagnostic :: [SuiteTarget] -> [SuiteTarget] -> (FilePath -> Bool) -> ProjectPackages -> Maybe Diagnostic
suiteListDiagnostic fast slow exempt packages =
    Diagnostic . Text.unlines . map renderSuiteListFinding . toList
        <$> nonEmpty (suiteListFindings fast slow (namedPackages packages) <> unnamedDescriptions exempt packages)

-- | Why the gate can't take the project's package directories from a project file.
type ProjectFileFinding :: Type
data ProjectFileFinding
    = -- | Cabal-syntax's reader of fields can't read the project file, with the line, the column, and the message of its error.
      UnreadableProjectFile Int Int Text
    | -- | The project file has no field @packages@.
      WithoutPackagesField
    | -- | The project file has more than one field @packages@.
      RepeatedPackagesField
    | -- | An entry of the field @packages@ is no plain relative directory: a glob, a package description, an absolute path, or a URL.
      UnplainPackageEntry Text
    | -- | The project file has the field @optional-packages@, whose packages the gate can't tell.
      OptionalPackagesField
    | -- | The project file at this path has the field with this name, @packages@ or @optional-packages@, inside a conditional section.
      NestedPackagesField FilePath Text
    | -- | The imported file at this path has the field @packages@, which the gate takes from the project file alone.
      ImportedPackagesField FilePath
    | -- | The imported file at this path has the field @optional-packages@.
      ImportedOptionalPackagesField FilePath
    | -- | The file at this path imports this entry, which is no local file but a URL, so the gate can't read it.
      RemoteImport FilePath Text
    | -- | The imported file at this path doesn't exist.
      MissingImport FilePath
    | -- | Cabal-syntax's reader of fields can't read the imported file at this path, with the line, the column, and the message of its error.
      UnreadableImport FilePath Int Int Text
    deriving stock (Eq, Ord, Show)

{- | The package directories that the field @packages@ of a project file names, in order, or every reason why the gate can't take them.

The project file has the layout of Cabal's fields, which Cabal-syntax reads, and the names of its fields compare without regard to case.
The field @packages@ must occur exactly once at the top level, and white space or commas separate its entries, across its lines.
Each entry must be a plain relative directory: no glob character among @*?[]{}@, no extension @.cabal@, no leading @/@, and no @:@ of a URL.
The reader refuses the field @optional-packages@, since its globs may name packages that the gate can't tell.
It reads the project file alone, and 'projectFileFindings' adds the files that the project file imports.
-}
projectPackageDirectories :: ByteString -> Either [ProjectFileFinding] [FilePath]
projectPackageDirectories bytes = case readFields bytes of
    Left failure -> Left [readFailure UnreadableProjectFile failure]
    Right fields -> case (optional, packageFields) of
        ([], [entries]) -> case [UnplainPackageEntry entry | entry <- entries, not (plainDirectory entry)] of
            [] -> Right (map Text.unpack entries)
            unplain -> Left unplain
        _ -> Left (optional <> packagesField)
      where
        named :: Text -> [[FieldLine Position]]
        named wanted = [fieldLines | Field (Name _ name) fieldLines <- fields, Text.toLower (decodeUtf8Lenient name) == wanted]

        packageFields :: [[Text]]
        packageFields = map entriesOf (named "packages")

        optional :: [ProjectFileFinding]
        optional = [OptionalPackagesField | not (null (named "optional-packages"))]

        packagesField :: [ProjectFileFinding]
        packagesField = case packageFields of
            [] -> [WithoutPackagesField]
            [_] -> []
            _ -> [RepeatedPackagesField]
  where
    -- The entries of a field's lines, which white space or commas separate.
    entriesOf :: [FieldLine Position] -> [Text]
    entriesOf fieldLines = filter (not . Text.null) (Text.split (\character -> character == ',' || isSpace character) (Text.unwords [decodeUtf8Lenient line | FieldLine _ line <- fieldLines]))

    plainDirectory :: Text -> Bool
    plainDirectory entry = not (Text.any (`elem` ("*?[]{}" :: String)) entry || ".cabal" `Text.isSuffixOf` entry || "/" `Text.isPrefixOf` entry || ":" `Text.isInfixOf` entry)

-- | The finding of a file that Cabal-syntax's reader of fields can't read, with the line, the column, and the message of its error.
readFailure :: (Int -> Int -> Text -> finding) -> ParseError -> finding
readFailure finding failure =
    finding
        (sourceLine (errorPos failure))
        (sourceColumn (errorPos failure))
        (oneLine (Text.pack (showErrorMessages "or" "unknown parse error" "expecting" "unexpected" "end of input" (errorMessages failure))))

{- | The lines of every field with this name at any depth, each with whether a conditional section encloses it, in the order of the file.
The names compare without regard to case, and the conditional sections are @if@, @elif@, and @else@.
-}
fieldsNamed :: Text -> [Field Position] -> [(Bool, [FieldLine Position])]
fieldsNamed wanted = inside False
  where
    inside :: Bool -> [Field Position] -> [(Bool, [FieldLine Position])]
    inside conditional = concatMap (entry conditional)

    entry :: Bool -> Field Position -> [(Bool, [FieldLine Position])]
    entry conditional field = case field of
        Field (Name _ name) fieldLines -> [(conditional, fieldLines) | lowered name == wanted]
        Section (Name _ name) _ nested -> inside (conditional || lowered name `elem` ["if", "elif", "else"]) nested

    lowered :: ByteString -> Text
    lowered = Text.toLower . decodeUtf8Lenient

-- | The entry of every field @import@ at any depth, in the order of the file, where an entry with @://@ is a URL.
importEntries :: [Field Position] -> [Text]
importEntries fields = filter (not . Text.null) [Text.strip (Text.unwords [decodeUtf8Lenient line | FieldLine _ line <- fieldLines]) | (_, fieldLines) <- fieldsNamed "import" fields]

-- | Whether an entry of an import is a URL and no local file.
remoteEntry :: Text -> Bool
remoteEntry = Text.isInfixOf "://"

-- | One line that names the reason and the entry that it concerns.
renderProjectFileFinding :: ProjectFileFinding -> Text
renderProjectFileFinding finding = case finding of
    UnreadableProjectFile line column message -> "Cabal-syntax can't read the project file at line " <> number line <> ", column " <> number column <> ": " <> message
    WithoutPackagesField -> "the project file has no field packages"
    RepeatedPackagesField -> "the project file has more than one field packages"
    UnplainPackageEntry entry -> "the field packages holds " <> entry <> ", which is no plain relative directory"
    OptionalPackagesField -> "the project file has the field optional-packages, whose packages the gate can't tell"
    NestedPackagesField path name -> Text.pack path <> " has the field " <> name <> " inside a conditional section, which the gate reads only at the top level"
    ImportedPackagesField path -> "the imported file " <> Text.pack path <> " has the field packages, which the gate takes from the project file alone"
    ImportedOptionalPackagesField path -> "the imported file " <> Text.pack path <> " has the field optional-packages"
    RemoteImport path entry -> Text.pack path <> " imports " <> entry <> ", which is no local file"
    MissingImport path -> "the imported file " <> Text.pack path <> " doesn't exist"
    UnreadableImport path line column message ->
        "Cabal-syntax can't read the imported file " <> Text.pack path <> " at line " <> number line <> ", column " <> number column <> ": " <> message

-- | The words of a message on one line, with each run of white space as one space.
oneLine :: Text -> Text
oneLine = Text.unwords . Text.words

{- | The local files that the project file at this path imports through its fields @import@, in order, each relative to that file's directory and normalised.
An import inside a conditional section counts as well.
An entry with @://@ is a URL and no local file, and a file that Cabal-syntax can't read imports nothing.
-}
localImports :: FilePath -> ByteString -> [FilePath]
localImports path bytes = case readFields bytes of
    Left _ -> []
    Right fields -> [normalise (takeDirectory path </> Text.unpack entry) | entry <- importEntries fields, not (remoteEntry entry)]

{- | The package directories of a project, or every reason why the gate can't take them.

The project file's own field @packages@ gives the directories, as 'projectPackageDirectories' reads them, and its findings come first.
The project file may hold neither @packages@ nor @optional-packages@ inside a conditional section, since cabal plans such packages too.
No imported file may hold the field @packages@ or @optional-packages@ anywhere, also inside a conditional section.
Every import of the project file and of each imported file must name a local file that exists and that Cabal-syntax reads.
The gate refuses a URL among the imports, since it can't read it.
The findings name the imported file, or the importing file of a URL.
-}
projectFileFindings :: ProjectFiles -> Either [ProjectFileFinding] [FilePath]
projectFileFindings (ProjectFiles (path, bytes) imported) = case (own, further) of
    (Right directories, []) -> Right directories
    _ -> Left (fromLeft [] own <> further)
  where
    own :: Either [ProjectFileFinding] [FilePath]
    own = projectPackageDirectories bytes

    further :: [ProjectFileFinding]
    further = projectFindings <> concatMap importFindings imported

    -- The project file's own reader gives the finding of a file that it can't read.
    projectFindings :: [ProjectFileFinding]
    projectFindings = case readFields bytes of
        Left _ -> []
        Right fields ->
            [NestedPackagesField path name | name <- packageFieldNames, any fst (fieldsNamed name fields)]
                <> [RemoteImport path entry | entry <- importEntries fields, remoteEntry entry]

    importFindings :: (FilePath, Maybe ByteString) -> [ProjectFileFinding]
    importFindings (importedPath, contents) = case readFields <$> contents of
        Nothing -> [MissingImport importedPath]
        Just (Left failure) -> [readFailure (UnreadableImport importedPath) failure]
        Just (Right fields) ->
            [ImportedPackagesField importedPath | not (null (fieldsNamed "packages" fields))]
                <> [ImportedOptionalPackagesField importedPath | not (null (fieldsNamed "optional-packages" fields))]
                <> [RemoteImport importedPath entry | entry <- importEntries fields, remoteEntry entry]

    packageFieldNames :: [Text]
    packageFieldNames = ["packages", "optional-packages"]

-- | The package directories of a project, or the diagnostic with one line for each reason why the gate can't take them.
projectPackages :: ProjectFiles -> Either Diagnostic [FilePath]
projectPackages files = case projectFileFindings files of
    Left findings -> Left (Diagnostic (Text.unlines (map renderProjectFileFinding findings)))
    Right directories -> Right directories
