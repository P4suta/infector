{-# LANGUAGE OverloadedStrings #-}

{- | The decision of the gate that keeps @ghc@ out of product components, applied to the bytes of each fixture.
Its diagnostic holds no path, so each fragment can only come from the explanation of a forbidden dependency.
A fixture with one forbidden dependency must give exactly one line, so a rule that also refuses an allowed dependency fails.
-}
module GhcFreeComponentsTests (ghcFreeComponentsTests) where

import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Harness (FixtureKind (AcceptedFixture, RejectedFixture), fixture, locateEnvironment)
import Infector.Policy.Gate (Diagnostic (Diagnostic))
import Infector.Policy.Gates (ghcFreeComponents)
import Infector.Policy.GhcFreeComponents (ghcFreeDiagnostic)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

ghcFreeComponentsTests :: TestTree
ghcFreeComponentsTests =
    testGroup
        "ghcFreeDiagnostic"
        ( map
            refusedOnce
            [ ("plugin-public-library-lists-ghc", "infector-plugin.cabal", ["library", "ghc"])
            , ("plugin-protocol-lists-ghc-in-a-conditional", "infector-plugin.cabal", ["library protocol", "ghc"])
            , ("plugin-fast-suite-lists-ghc-through-a-common-stanza", "infector-plugin.cabal", ["test-suite infector-plugin-test", "ghc"])
            , ("tool-library-lists-plugin", "infector.cabal", ["library", "infector-plugin"])
            , ("tool-protocol-lists-plugin-protocol", "infector.cabal", ["library protocol", "infector-plugin"])
            , ("tool-executable-lists-plugin", "infector.cabal", ["executable infector", "infector-plugin"])
            , ("tool-suite-lists-ghc", "infector.cabal", ["test-suite infector-test", "ghc"])
            , ("plugin-protocol-lists-ghc-only-in-an-else-branch", "infector-plugin.cabal", ["library protocol", "ghc"])
            , ("tool-foreign-library-lists-plugin", "infector.cabal", ["foreign-library infector-bridge", "infector-plugin"])
            ]
            <> map
                refusedOnLines
                [ ("plugin-foreign-library-and-benchmark-list-ghc", "infector-plugin.cabal", [["foreign-library infector-shim", "ghc"], ["benchmark infector-plugin-bench", "ghc"]])
                , ("tool-library-lists-ghc-and-plugin", "infector.cabal", [["library", "ghc"], ["library", "infector-plugin"]])
                ]
            <> map
                refusedExactly
                [ ("plugin-fast-suite-lists-ghc-api", "infector-plugin.cabal", "test-suite infector-plugin-test lists infector-plugin:ghc-api")
                , ("plugin-protocol-lists-ghc-api-only-in-an-else-branch", "infector-plugin.cabal", "library protocol lists infector-plugin:ghc-api")
                , ("plugin-fast-suite-lists-two-libraries-in-one-entry", "infector-plugin.cabal", "test-suite infector-plugin-test lists infector-plugin:ghc-api")
                , ("plugin-fast-suite-lists-public-library", "infector-plugin.cabal", "test-suite infector-plugin-test lists infector-plugin")
                , ("tool-suite-lists-plugin", "infector.cabal", "test-suite infector-test lists infector-plugin")
                , ("tool-end-to-end-suite-lists-ghc-api", "infector.cabal", "test-suite infector-e2e lists infector-plugin:ghc-api")
                , ("tool-benchmark-lists-plugin", "infector.cabal", "benchmark infector-bench lists infector-plugin")
                , ("plugin-executable-named-ghc-api-lists-ghc", "infector-plugin.cabal", "executable ghc-api lists ghc")
                , ("tool-benchmark-named-end-to-end-suite-lists-plugin", "infector.cabal", "benchmark infector-e2e lists infector-plugin")
                , ("tool-executable-named-like-a-suite-lists-plugin-protocol", "infector.cabal", "executable infector-test lists infector-plugin:protocol")
                ]
            <> [ refusedWithLines
                    ( "plugin-benchmark-named-compile-suite-lists-ghc-and-plugin"
                    , "infector-plugin.cabal"
                    ,
                        [ "benchmark infector-plugin-compile-test lists ghc"
                        , "benchmark infector-plugin-compile-test lists infector-plugin"
                        , "benchmark infector-plugin-compile-test lists infector-plugin:ghc-api"
                        ]
                    )
               , testCase "refuses the bytes of unparsable-description" $
                    fixtureDiagnostic RejectedFixture "unparsable-description" "infector.cabal" >>= assertRefused []
               , testCase "refuses the bytes of renamed-package and names the package" $
                    fixtureDiagnostic RejectedFixture "renamed-package" "infector.cabal" >>= assertRefused ["infector-cli"]
               , testCase "accepts the bytes of plugin-ghc-only-where-allowed" $
                    fixtureDiagnostic AcceptedFixture "plugin-ghc-only-where-allowed" "infector-plugin.cabal" >>= (@?= Nothing)
               , testCase "accepts the bytes of tool-plugin-only-in-end-to-end-suite" $
                    fixtureDiagnostic AcceptedFixture "tool-plugin-only-in-end-to-end-suite" "infector.cabal" >>= (@?= Nothing)
               , testCase "accepts the bytes of tool-suite-and-benchmark-list-plugin-protocol" $
                    fixtureDiagnostic AcceptedFixture "tool-suite-and-benchmark-list-plugin-protocol" "infector.cabal" >>= (@?= Nothing)
               , testCase "accepts the bytes of tool-suite-lists-another-plugin-library" $
                    fixtureDiagnostic AcceptedFixture "tool-suite-lists-another-plugin-library" "infector.cabal" >>= (@?= Nothing)
               ]
        )

-- | A test that the decision refuses the bytes of a fixture with one line for each forbidden dependency, in order, each holding its fragments.
refusedOnLines :: (FilePath, FilePath, [[Text]]) -> TestTree
refusedOnLines (name, file, lineFragments) =
    testCase ("refuses the bytes of " <> name <> " with one line for each forbidden dependency") $ do
        diagnostic <- fixtureDiagnostic RejectedFixture name file
        case diagnostic of
            Just (Diagnostic text) -> do
                length (Text.lines text) @?= length lineFragments
                sequence_
                    [ assertBool ("the line " <> show line <> " lacks one of " <> show fragments) (all (`Text.isInfixOf` line) fragments)
                    | (line, fragments) <- zip (Text.lines text) lineFragments
                    ]
            Nothing -> assertFailure ("expected a diagnostic with " <> show (length lineFragments) <> " lines, got none")

{- | A test that the decision refuses the bytes of a fixture with exactly this one line.
The line ends with the entry as the description spells it, so an entry of @infector-plugin@ can't pass for one of its internal libraries.
-}
refusedExactly :: (FilePath, FilePath, Text) -> TestTree
refusedExactly (name, file, line) =
    testCase ("refuses the bytes of " <> name <> " with the one line " <> show line) $
        fixtureDiagnostic RejectedFixture name file >>= (@?= Just (Diagnostic (line <> "\n")))

{- | A test that the decision refuses the bytes of a fixture with exactly these lines in this order.
A component that carries the name of an allowed one under another kind gives a line for each entry, so a rule that judges by the name alone fails it.
-}
refusedWithLines :: (FilePath, FilePath, [Text]) -> TestTree
refusedWithLines (name, file, lines') =
    testCase ("refuses the bytes of " <> name <> " with the lines " <> show lines') $
        fixtureDiagnostic RejectedFixture name file >>= (@?= Just (Diagnostic (Text.unlines lines')))

-- | A test that the decision refuses the bytes of a fixture with one forbidden dependency on exactly one line, which holds every fragment.
refusedOnce :: (FilePath, FilePath, [Text]) -> TestTree
refusedOnce (name, file, fragments) =
    testCase ("refuses the bytes of " <> name <> " on one line that names the component and the package") $ do
        diagnostic <- fixtureDiagnostic RejectedFixture name file
        assertRefused fragments diagnostic
        fmap (\(Diagnostic text) -> length (Text.lines text)) diagnostic @?= Just 1

-- | The decision about the bytes of one file of a fixture.
fixtureDiagnostic :: FixtureKind -> FilePath -> FilePath -> IO (Maybe Diagnostic)
fixtureDiagnostic kind name file = do
    environment <- locateEnvironment
    directory <- fixture environment ghcFreeComponents kind name
    ghcFreeDiagnostic <$> ByteString.readFile (directory </> file)

-- | Asserts a diagnostic that holds every fragment.
assertRefused :: [Text] -> Maybe Diagnostic -> Assertion
assertRefused fragments diagnostic = case diagnostic of
    Just (Diagnostic text) ->
        assertBool ("the diagnostic lacks one of " <> show fragments <> ":\n" <> Text.unpack text) (all (`Text.isInfixOf` text) fragments)
    Nothing -> assertFailure ("expected a diagnostic with " <> show fragments <> ", got none")
