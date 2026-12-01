{-# LANGUAGE OverloadedStrings #-}

-- | The rule that the fast and the slow suites partition the project's test suites, the reader of the project file, and the lines of their findings.
module SuiteListTests (suiteListTests) where

import Data.ByteString (ByteString)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.Policy.Gate (ProjectFiles (ProjectFiles), ProjectPackage (ProjectPackage), ProjectPackages (ProjectPackages))
import Infector.Policy.Suites (
    ProjectFileFinding (ImportedOptionalPackagesField, ImportedPackagesField, MissingImport, NestedPackagesField, OptionalPackagesField, RemoteImport, RepeatedPackagesField, UnplainPackageEntry, UnreadableImport, UnreadableProjectFile, WithoutPackagesField),
    SuiteList (FastSuites, SlowSuites),
    SuiteListFinding (DoublyListedSuite, EmptySuiteList, MissingSuite, PackageWithDescriptions, PackageWithoutDescription, RepeatedSuite, UnlistedSuite, UnnamedDescription, UnreadableDescription),
    SuiteTarget (SuiteTarget),
    localImports,
    projectFileFindings,
    projectPackageDirectories,
    renderProjectFileFinding,
    renderSuiteListFinding,
    renderSuiteTarget,
    suiteListFindings,
    unnamedDescriptions,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

suiteListTests :: TestTree
suiteListTests = testGroup "suite lists" [findingTests, unnamedDescriptionTests, projectFileTests, importTests, renderingTests]

-- | The fast suites of the examples: one suite of each of two packages.
fast :: [SuiteTarget]
fast = [SuiteTarget "alpha" "alpha-fast", SuiteTarget "beta" "beta-fast"]

-- | The slow suites of the examples.
slow :: [SuiteTarget]
slow = [SuiteTarget "alpha" "alpha-slow"]

-- | A package description with this package name and these test suites, which Cabal-syntax reads.
description :: Text -> [Text] -> ByteString
description name suites =
    encodeUtf8 . Text.unlines $
        ["cabal-version: 3.12", "name: " <> name, "version: 0", ""]
            <> concat [["test-suite " <> suite, "  type: exitcode-stdio-1.0", "  main-is: Main.hs", ""] | suite <- suites]

-- | A package directory with one description of this package name and these test suites.
package :: FilePath -> Text -> [Text] -> ProjectPackage
package directory name suites = ProjectPackage directory [(descriptionPath directory name, description name suites)]

descriptionPath :: FilePath -> Text -> FilePath
descriptionPath directory name = directory <> "/" <> Text.unpack name <> ".cabal"

-- | The two packages whose suites the example lists partition.
partitioned :: [ProjectPackage]
partitioned = [package "alpha" "alpha" ["alpha-fast", "alpha-slow"], package "beta" "beta" ["beta-fast"]]

findingTests :: TestTree
findingTests =
    testGroup
        "suiteListFindings"
        [ testCase "accepts packages whose test suites the two lists partition, beside a package without a test suite" $
            suiteListFindings fast slow (partitioned <> [package "gamma" "gamma" []]) @?= []
        , testCase "names a test suite in neither list with its description" $
            suiteListFindings fast slow [package "alpha" "alpha" ["alpha-fast", "alpha-slow", "alpha-extra"], package "beta" "beta" ["beta-fast"]]
                @?= [UnlistedSuite "alpha/alpha.cabal" (SuiteTarget "alpha" "alpha-extra")]
        , testCase "names a test suite in both lists with its description, and never as repeated in one list" $
            suiteListFindings fast (slow <> [SuiteTarget "beta" "beta-fast"]) partitioned
                @?= [DoublyListedSuite "beta/beta.cabal" (SuiteTarget "beta" "beta-fast")]
        , testCase "names a target that one list names twice, once" $
            suiteListFindings (fast <> [SuiteTarget "alpha" "alpha-fast", SuiteTarget "alpha" "alpha-fast"]) slow partitioned
                @?= [RepeatedSuite FastSuites (SuiteTarget "alpha" "alpha-fast")]
        , testCase "names a listed target whose package has no such stanza" $
            suiteListFindings fast (slow <> [SuiteTarget "beta" "beta-gone"]) partitioned
                @?= [MissingSuite SlowSuites (SuiteTarget "beta" "beta-gone")]
        , testCase "names every listed target of a package that the project lacks" $
            sort (suiteListFindings fast slow [package "alpha" "alpha" ["alpha-fast", "alpha-slow"]])
                @?= [MissingSuite FastSuites (SuiteTarget "beta" "beta-fast")]
        , testCase "matches a suite by its package and its name, so the same name in another package is in neither list" $
            suiteListFindings fast slow [package "alpha" "alpha" ["alpha-fast", "alpha-slow"], package "beta" "beta" ["beta-fast", "alpha-fast"]]
                @?= [UnlistedSuite "beta/beta.cabal" (SuiteTarget "beta" "alpha-fast")]
        , testCase "names an empty list" $
            suiteListFindings fast [] [package "alpha" "alpha" ["alpha-fast"], package "beta" "beta" ["beta-fast"]]
                @?= [EmptySuiteList SlowSuites]
        , testCase "names a package directory without a description, and one with two, which give no suite" $
            sort
                ( suiteListFindings
                    fast
                    slow
                    ( partitioned
                        <> [ ProjectPackage "gamma" []
                           , ProjectPackage "delta" [("delta/delta.cabal", description "delta" []), ("delta/epsilon.cabal", description "epsilon" ["epsilon-test"])]
                           ]
                    )
                )
                @?= sort [PackageWithoutDescription "gamma", PackageWithDescriptions "delta" ["delta/delta.cabal", "delta/epsilon.cabal"]]
        , testCase "names a description that Cabal-syntax can't read alone, without the listed targets that it might hold" $ do
            let findings = suiteListFindings fast slow [ProjectPackage "alpha" [("alpha/alpha.cabal", "name: alpha\ntest-suite\n  type: {\n")], package "beta" "beta" ["beta-fast"]]
            ([path | UnreadableDescription path _ _ _ <- findings], length findings) @?= (["alpha/alpha.cabal"], 1)
        ]

projectFileTests :: TestTree
projectFileTests =
    testGroup
        "projectPackageDirectories"
        [ testCase "takes the directories of the field packages across its lines, beside other fields and an import" $
            projectPackageDirectories "packages:\n  policy\n  infector\n  infector/plugin\nindex-state: 2026-11-30T02:17:49Z\ntests: True\nimport: cabal/warnings.project\n"
                @?= Right ["policy", "infector", "infector/plugin"]
        , testCase "splits the entries at commas and white space, and compares the field's name without regard to case" $
            projectPackageDirectories "Packages: alpha, beta/\n  ./gamma .\n"
                @?= Right ["alpha", "beta/", "./gamma", "."]
        , testCase "reads the field packages written in capitals, as cabal does" $
            projectPackageDirectories "PACKAGES: alpha\n" @?= Right ["alpha"]
        , testCase "reads a project file that starts with a byte-order mark, as cabal does" $
            projectPackageDirectories "\xEF\xBB\xBFpackages: alpha\n" @?= Right ["alpha"]
        , testCase "refuses a glob, a package description, an absolute path, and a URL, naming each entry" $
            either sort (const []) (projectPackageDirectories "packages: alpha */ beta/beta.cabal /work/gamma https://example.org/delta.tar.gz\n")
                @?= sort [UnplainPackageEntry "*/", UnplainPackageEntry "beta/beta.cabal", UnplainPackageEntry "/work/gamma", UnplainPackageEntry "https://example.org/delta.tar.gz"]
        , testCase "refuses a project file without the field packages" $
            projectPackageDirectories "tests: True\n" @?= Left [WithoutPackagesField]
        , testCase "refuses a second field packages" $
            projectPackageDirectories "packages: alpha\npackages: beta\n" @?= Left [RepeatedPackagesField]
        , testCase "refuses the field optional-packages" $
            projectPackageDirectories "packages: alpha\noptional-packages: vendor/*/\n" @?= Left [OptionalPackagesField]
        , testCase "refuses a project file that Cabal-syntax's reader of fields can't read" $
            either (\findings -> [() | UnreadableProjectFile{} <- findings]) (const []) (projectPackageDirectories "packages: alpha\n}\n")
                @?= [()]
        ]

unnamedDescriptionTests :: TestTree
unnamedDescriptionTests =
    testGroup
        "unnamedDescriptions"
        [ testCase "names a description outside every named package directory, and one in a subdirectory of a named one" $
            unnamedDescriptions (const False) (ProjectPackages "." partitioned ["alpha/alpha.cabal", "alpha/sub/sub.cabal", "beta/beta.cabal", "tools/tools.cabal"])
                @?= [UnnamedDescription "alpha/sub/sub.cabal", UnnamedDescription "tools/tools.cabal"]
        , testCase "compares the paths of the descriptions after normalising them" $
            unnamedDescriptions (const False) (ProjectPackages "." partitioned ["./alpha/alpha.cabal", "beta//beta.cabal"])
                @?= []
        , testCase "exempts a description by its path relative to the project's directory" $
            unnamedDescriptions
                (\path -> take (length ("fixtures/" :: String)) path == "fixtures/")
                ( ProjectPackages
                    "/work/project"
                    [package "/work/project/alpha" "alpha" ["alpha-fast", "alpha-slow"]]
                    ["/work/project/alpha/alpha.cabal", "/work/project/fixtures/scoreboard/scoreboard.cabal", "/work/project/tools/tools.cabal"]
                )
                @?= [UnnamedDescription "/work/project/tools/tools.cabal"]
        ]

-- | A project file at the repository root with one package and these further lines.
rootProject :: ByteString -> (FilePath, ByteString)
rootProject further = ("./cabal.project", "packages: alpha\n" <> further)

importTests :: TestTree
importTests =
    testGroup
        "imports"
        [ testCase "takes each local import relative to the importing file's directory, in order, also inside a conditional, and never a URL" $
            ( localImports "./cabal.project" "packages: alpha\nimport: cabal/warnings.project\nimport: https://example.org/shared.project\nif os(linux)\n  import: linux.project\nimport: /work/shared.project\n"
            , localImports "cabal/warnings.project" "import: more.project\n"
            , localImports "cabal/broken.project" "import: more.project\n}\n"
            )
                @?= (["cabal/warnings.project", "linux.project", "/work/shared.project"], ["cabal/more.project"], [])
        , testCase "takes the project file's packages beside imports without packages, also through a nested import" $
            projectFileFindings
                ( ProjectFiles
                    (rootProject "import: cabal/warnings.project\n")
                    [ ("cabal/warnings.project", Just "program-options\n  ghc-options: -Werror\nimport: more.project\n")
                    , ("cabal/more.project", Just "tests: True\n")
                    ]
                )
                @?= Right ["alpha"]
        , testCase "refuses the fields packages and optional-packages inside a conditional section of the project file and names that file" $
            map
                (\further -> projectFileFindings (ProjectFiles (rootProject further) []))
                ["if os(darwin)\n  packages: beta\n", "if os(darwin)\n  optional-packages: vendor/*/\n"]
                @?= [Left [NestedPackagesField "./cabal.project" "packages"], Left [NestedPackagesField "./cabal.project" "optional-packages"]]
        , testCase "refuses the field packages in an imported file and names that file" $
            projectFileFindings (ProjectFiles (rootProject "import: cabal/extra.project\n") [("cabal/extra.project", Just "packages: tools\n")])
                @?= Left [ImportedPackagesField "cabal/extra.project"]
        , testCase "refuses the field optional-packages inside a conditional of a nested import and names that file" $
            projectFileFindings
                ( ProjectFiles
                    (rootProject "import: cabal/a.project\n")
                    [("cabal/a.project", Just "import: b.project\n"), ("cabal/b.project", Just "if os(linux)\n  optional-packages: vendor/*/\n")]
                )
                @?= Left [ImportedOptionalPackagesField "cabal/b.project"]
        , testCase "refuses a URL among the imports of the project file and of an imported file, naming the importing file and the URL" $
            either sort (const []) (projectFileFindings (ProjectFiles (rootProject "import: https://example.org/root.project\nimport: cabal/a.project\n") [("cabal/a.project", Just "import: https://example.org/nested.project\n")]))
                @?= sort [RemoteImport "./cabal.project" "https://example.org/root.project", RemoteImport "cabal/a.project" "https://example.org/nested.project"]
        , testCase "refuses an imported file that doesn't exist and names it" $
            projectFileFindings (ProjectFiles (rootProject "import: cabal/gone.project\n") [("cabal/gone.project", Nothing)])
                @?= Left [MissingImport "cabal/gone.project"]
        , testCase "refuses an imported file that Cabal-syntax's reader of fields can't read and names it" $
            either (\findings -> [path | UnreadableImport path _ _ _ <- findings]) (const []) (projectFileFindings (ProjectFiles (rootProject "import: cabal/broken.project\n") [("cabal/broken.project", Just "tests: True\n}\n")]))
                @?= ["cabal/broken.project"]
        , testCase "keeps the findings of the project file beside those of its imports" $
            either sort (const []) (projectFileFindings (ProjectFiles ("./cabal.project", "import: cabal/extra.project\n") [("cabal/extra.project", Just "packages: tools\n")]))
                @?= sort [WithoutPackagesField, ImportedPackagesField "cabal/extra.project"]
        ]

renderingTests :: TestTree
renderingTests =
    testGroup
        "rendering"
        [ testCase "renders a target as Cabal's command line names it" $
            renderSuiteTarget (SuiteTarget "infector" "infector-test") @?= "infector:test:infector-test"
        , testCase "renders each finding of the lists as one line that names its directory, description, list, and target" $
            map
                renderSuiteListFinding
                [ PackageWithoutDescription "gamma"
                , PackageWithDescriptions "delta" ["delta/delta.cabal", "delta/epsilon.cabal"]
                , UnreadableDescription "alpha/alpha.cabal" 3 5 "unexpected '{'"
                , UnlistedSuite "alpha/alpha.cabal" (SuiteTarget "alpha" "alpha-extra")
                , DoublyListedSuite "beta/beta.cabal" (SuiteTarget "beta" "beta-fast")
                , RepeatedSuite FastSuites (SuiteTarget "alpha" "alpha-fast")
                , MissingSuite SlowSuites (SuiteTarget "beta" "beta-gone")
                , EmptySuiteList FastSuites
                , UnnamedDescription "tools/tools.cabal"
                ]
                @?= [ "gamma holds no package description"
                    , "delta holds more than one package description: delta/delta.cabal, delta/epsilon.cabal"
                    , "alpha/alpha.cabal: Cabal-syntax can't read the description at line 3, column 5: unexpected '{'"
                    , "alpha/alpha.cabal: the test suite alpha:test:alpha-extra is in neither the fast nor the slow suites"
                    , "beta/beta.cabal: the test suite beta:test:beta-fast is in both the fast and the slow suites"
                    , "the fast suites name alpha:test:alpha-fast more than once"
                    , "the slow suites name beta:test:beta-gone, which no package of the project has"
                    , "the fast suites name no suite"
                    , "tools/tools.cabal: the project holds this package description, but its project file names no package directory that holds it"
                    ]
        , testCase "renders each reason for a refused project file as one line that names its entry" $
            map
                renderProjectFileFinding
                [UnreadableProjectFile 2 3 "unexpected '{'", WithoutPackagesField, RepeatedPackagesField, UnplainPackageEntry "*/", OptionalPackagesField]
                @?= [ "Cabal-syntax can't read the project file at line 2, column 3: unexpected '{'"
                    , "the project file has no field packages"
                    , "the project file has more than one field packages"
                    , "the field packages holds */, which is no plain relative directory"
                    , "the project file has the field optional-packages, whose packages the gate can't tell"
                    ]
        , testCase "renders each reason for a refused import as one line that names the imported or the importing file" $
            map
                renderProjectFileFinding
                [ ImportedPackagesField "cabal/extra.project"
                , ImportedOptionalPackagesField "cabal/b.project"
                , RemoteImport "./cabal.project" "https://example.org/shared.project"
                , MissingImport "cabal/gone.project"
                , UnreadableImport "cabal/broken.project" 2 1 "unexpected '}'"
                , NestedPackagesField "./cabal.project" "packages"
                ]
                @?= [ "the imported file cabal/extra.project has the field packages, which the gate takes from the project file alone"
                    , "the imported file cabal/b.project has the field optional-packages"
                    , "./cabal.project imports https://example.org/shared.project, which is no local file"
                    , "the imported file cabal/gone.project doesn't exist"
                    , "Cabal-syntax can't read the imported file cabal/broken.project at line 2, column 1: unexpected '}'"
                    , "./cabal.project has the field packages inside a conditional section, which the gate reads only at the top level"
                    ]
        ]
