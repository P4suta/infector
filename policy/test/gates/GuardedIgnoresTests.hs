{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The closed list of ignored advisories and the decision that holds the HLint configuration to it, beyond the fixtures of the gate.
module GuardedIgnoresTests (guardedIgnoresTests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit)
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.List (find)
import Data.String (fromString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Harness (assertFindings, locateEnvironment, withScratch)
import Hedgehog (Gen, Property, annotate, assert, cover, evalIO, forAll, property)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Policy.Gate (Environment (repositoryRoot), Gate (gateDefaultTargets), Verdict (Accepted))
import Infector.Policy.Gates (guardedIgnores)
import Infector.Policy.GuardedIgnores (
    GuardRule (RestrictedFunction, RestrictedModule),
    GuardedIgnore (GuardedIgnore),
    guardedAdvisories,
    lintConfigurationFindings,
 )
import Infector.Policy.Run (runGate)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

guardedIgnoresTests :: TestTree
guardedIgnoresTests =
    testGroup
        "guarded ignores"
        [ testCase "holds HSEC-2023-0007 on base alone, with a reason and the restrictions of the two functions that it names and their lexer" $
            guardedAdvisories
                @?= [ GuardedIgnore
                        "HSEC-2023-0007"
                        "base"
                        "base has no fixed release, and the lint gate refuses the functions that the advisory names"
                        [RestrictedFunction "numberToRational", RestrictedFunction "readFloat", RestrictedModule "Text.Read.Lex"]
                    ]
        , testCase "decides with the list that it receives, so a further ignore needs its own restriction" $ do
            let further = guardedAdvisories <> [GuardedIgnore "HSEC-2099-0001" "toml-reader" "a reason" [RestrictedFunction "unsafeCoerce"]]
            lintConfigurationFindings guardedAdvisories minimalConfiguration @?= []
            assertBool
                "expected a finding of the missing restriction that names HSEC-2099-0001 and unsafeCoerce"
                (any (\finding -> all (`Text.isInfixOf` finding) ["HSEC-2099-0001", "unsafeCoerce"]) (lintConfigurationFindings further minimalConfiguration))
        , testProperty "names the line of any byte outside printable ASCII and the line feed, at any place of an accepted configuration" byteProperty
        , testCase "names the line of each byte that YAML reads as a break or keeps in a name, which a split at line feeds would miss" $
            [(label, any (namesLine number) (lintConfigurationFindings guardedAdvisories bytes)) | (label, bytes, number) <- byteExamples]
                @?= [(label, True) | (label, _, _) <- byteExamples]
        , testCase "holds the bytes of policy/core-purity.yaml among the default targets of the gate" . withScratch $ \scratch -> do
            environment <- locateEnvironment
            let root = environment{repositoryRoot = scratch}
                rules = scratch </> "policy" </> "core-purity.yaml"
            acceptedConfiguration >>= ByteString.writeFile (scratch </> ".hlint.yaml")
            createDirectoryIfMissing True (scratch </> "policy")
            ByteString.readFile (repositoryRoot environment </> "policy" </> "core-purity.yaml") >>= ByteString.writeFile rules
            accepted <- runGate root guardedIgnores (gateDefaultTargets guardedIgnores)
            assertBool ("expected an acceptance of the repository's files, got " <> show accepted) (accepted == Accepted)
            ByteString.writeFile rules "# The rules of the core.\n- modules:\n\t- {name: [System.IO], within: []}\n"
            runGate root guardedIgnores (gateDefaultTargets guardedIgnores) >>= assertFindings ["core-purity.yaml", "line 3"]
        , testProperty "names the line of a line shaped like YAML outside the forms, at any place of an accepted configuration" strayLineProperty
        , testProperty "names the line when an entry of an accepted configuration loses its key within, repeats it, or gives it a member" withinProperty
        ]

-- | A configuration that holds the guards of 'guardedAdvisories' alone, in the inline form.
minimalConfiguration :: ByteString
minimalConfiguration = "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n"

-- | The repository's configuration, as the accepting fixture of the gate copies it.
acceptedConfiguration :: IO ByteString
acceptedConfiguration = do
    environment <- locateEnvironment
    ByteString.readFile (repositoryRoot environment </> "policy" </> "fixtures" </> "guarded-ignores" </> "accepted" </> "guarded-ignore" </> ".hlint.yaml")

-- | Whether a finding names this line: the words @line@ and its number, with no further digit after them.
namesLine :: Int -> Text -> Bool
namesLine number finding = any (endsNumber . Text.drop (Text.length marker) . snd) (Text.breakOnAll marker finding)
  where
    marker :: Text
    marker = "line " <> Text.pack (show number)

    endsNumber :: Text -> Bool
    endsNumber rest = case Text.uncons rest of
        Just (next, _) -> not (isDigit next)
        Nothing -> True

-- | One byte outside the stated set, inserted anywhere in an accepted configuration, gives a finding that names its line.
byteProperty :: Property
byteProperty = property $ do
    accepted <- evalIO acceptedConfiguration
    position <- forAll (Gen.int (Range.linear 0 (ByteString.length accepted)))
    byte <- forAll (Gen.filter (\candidate -> candidate /= 0x0A && (candidate < 0x20 || candidate > 0x7E)) (Gen.word8 Range.constantBounded))
    let (before, after) = ByteString.splitAt position accepted
        findings = lintConfigurationFindings guardedAdvisories (before <> ByteString.singleton byte <> after)
    annotate (show findings)
    assert (any (namesLine (1 + ByteString.count 0x0A before)) findings)

-- | The shapes of lines that stay outside the forms wherever they go.
type StrayKind :: Type
data StrayKind = OtherItem | FlowMap | OtherIndentation | OtherCase | DocumentMarker | ValueWithoutSpace
    deriving stock (Eq, Show, Enum, Bounded)

{- | A line shaped like YAML that HLint reads, which stays outside the forms wherever it goes.
No such line is blank, a comment in column 0, or a line of a form, so its finding can name the line where it stands.
-}
strayLine :: Gen (StrayKind, Text)
strayLine = do
    name <- Gen.element ["readFloat", "numberToRational", "Text.Read.Lex", "unsafePerformIO"]
    Gen.choice
        [ (,) OtherItem <$> Gen.element ["- ignore: {name: Avoid restricted function}", "- arguments: [--no-exit-code]", "- warn: {name: " <> name <> "}", "- error: {name: Parse error}", "- group: {name: generalise, enabled: true}", "- extensions:"]
        , (,) FlowMap <$> Gen.element ["    - {name: [" <> name <> "], within: []}", "- functions: [{name: " <> name <> ", within: []}]"]
        , (,) OtherIndentation <$> do
            width <- Gen.element [1, 2, 3, 5, 7, 9]
            body <- Gen.element ["- name: [" <> name <> "]", "within: []", "- " <> name, "message: Parse numbers with read."]
            pure (Text.replicate width " " <> body)
        , (,) OtherCase <$> Gen.element ["      Within: []", "    - Name: [" <> name <> "]", "- Functions:", "      MESSAGE: Parse numbers with read."]
        , (,) DocumentMarker <$> Gen.element ["---", "..."]
        , (,) ValueWithoutSpace <$> Gen.element ["      within:[]", "    - name:[" <> name <> "]", "      message:Parse numbers with read."]
        ]

-- | One line outside the forms, inserted anywhere in an accepted configuration, gives a finding that names its line.
strayLineProperty :: Property
strayLineProperty = property $ do
    accepted <- evalIO acceptedLines
    position <- forAll (Gen.int (Range.linear 0 (length accepted)))
    (kind, stray) <- forAll strayLine
    for_ [minBound .. maxBound] $ \covered -> cover 1 (fromString (show covered)) (kind == covered)
    let findings = lintConfigurationFindings guardedAdvisories (encodeUtf8 (Text.unlines (take position accepted <> [stray] <> drop position accepted)))
    annotate (show findings)
    assert (any (namesLine (position + 1)) findings)

-- | A change of the key @within@ of one entry.
type WithinChange :: Type
data WithinChange = DropWithin | RepeatWithin | ExceptionsInWithin
    deriving stock (Eq, Show, Enum, Bounded)

{- | Dropping the key @within@ of an entry of an accepted configuration, repeating it, or giving it a member gives a finding at that line.
A dropped key's finding names the line of the entry's names, a repeated key's names the second key, and a member's names its own line.
-}
withinProperty :: Property
withinProperty = property $ do
    accepted <- evalIO acceptedLines
    let numbered = zip [0 :: Int ..] accepted
        nameLineBefore index = maybe 0 fst (find (Text.isPrefixOf "    - name:" . snd) (reverse (take index numbered)))
    index <- forAll (Gen.element [index | (index, line) <- numbered, line == "      within: []"])
    change <- forAll Gen.enumBounded
    let (changed, number) = case change of
            DropWithin -> (take index accepted <> drop (index + 1) accepted, nameLineBefore index + 1)
            RepeatWithin -> (take (index + 1) accepted <> ["      within: []"] <> drop (index + 1) accepted, index + 2)
            ExceptionsInWithin -> (take index accepted <> ["      within: [Infector.Policy.Victim]"] <> drop (index + 1) accepted, index + 1)
        findings = lintConfigurationFindings guardedAdvisories (encodeUtf8 (Text.unlines changed))
    annotate (show findings)
    assert (any (namesLine number) findings)

-- | The lines of the repository's configuration, as the accepting fixture of the gate copies it.
acceptedLines :: IO [Text]
acceptedLines = Text.lines . decodeUtf8Lenient <$> acceptedConfiguration

{- | Configurations with one byte that YAML reads otherwise than a split at line feeds does, each with the line that the finding must name.
A carriage return, U+0085, U+2028, and U+2029 end a line for YAML, so after a comment they would start a line that the decision never reads.
-}
byteExamples :: [(Text, ByteString, Int)]
byteExamples =
    [ ("a carriage return after a comment", "# note\r- arguments: [--no-exit-code]\n" <> minimalConfiguration, 1)
    , ("U+0085 after a comment", "# note\xC2\x85- functions:\n" <> minimalConfiguration, 1)
    , ("U+2028 after a message", "- functions:\n    - name: [numberToRational, readFloat]\n      within: []\n      message: Parse numbers with read.\xE2\x80\xA8    - name: [readFloat]\n", 4)
    , ("U+2029 after a comment", "- functions:\n# note\xE2\x80\xA9- ignore: {name: Avoid restricted function}\n" <> minimalConfiguration, 2)
    , ("a non-breaking space in an inline list", "- functions:\n    - name: [numberToRational,\xC2\xA0readFloat]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n", 2)
    , ("a byte-order mark", "\xEF\xBB\xBF" <> minimalConfiguration, 1)
    , ("a tab", "- functions:\n\t- name: [numberToRational, readFloat]\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n", 2)
    , ("a form feed", "- functions:\n    - name: [numberToRational, readFloat]\n\f\n      within: []\n- modules:\n    - name: [Text.Read.Lex]\n      within: []\n", 3)
    ]
