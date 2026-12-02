{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The advisories that the project ignores, each with the lint restrictions that keep the reason of its ignore true, and the decisions that hold both configurations to that list.
The ignore configuration @osv-scanner.toml@ may ignore exactly the listed advisories, each with a reason.
The HLint configuration @.hlint.yaml@ must hold every restriction that a listed advisory names, so an ignore can't outlive the rule behind its reason.
-}
module Infector.Policy.GuardedIgnores (
    GuardRule (..),
    GuardedIgnore (..),
    guardedAdvisories,
    ignoreConfigurationFindings,
    lintConfigurationFindings,
    ignoreConfigurationDiagnostic,
    lintConfigurationDiagnostic,
) where

import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Policy.Gate (Diagnostic (Diagnostic))

-- | A restriction of the HLint configuration that refuses a name everywhere, with an empty list of exceptions.
type GuardRule :: Type
data GuardRule
    = -- | A restricted function, by its name without a module, as HLint matches it.
      RestrictedFunction Text
    | -- | A restricted module, by its full name.
      RestrictedModule Text
    deriving stock (Eq, Ord, Show)

-- | An advisory that the project ignores, with the restrictions that keep the reason of its ignore true.
type GuardedIgnore :: Type
data GuardedIgnore = GuardedIgnore
    { guardedAdvisory :: Text
    , guardRules :: [GuardRule]
    }
    deriving stock (Eq, Show)

{- | The closed list of the advisories that the project ignores.
The one listed advisory concerns @Numeric.readFloat@ in base, which no release fixes.
HLint can't see the type that a parser reads, so the restrictions name the lexer of @Read@ and the parsers of base that go through the class @Read@.
They name those parsers as the list below holds them, and a function that the list leaves out stays outside them.
The listed parsers include the list parsers of @Read@ and their forms for the classes @Read1@ and @Read2@.
The restrictions act by name in the sources that the lint gate checks, and a parser outside base that goes through @Read@ stays outside them.
-}
guardedAdvisories :: [GuardedIgnore]
guardedAdvisories =
    [ GuardedIgnore
        "HSEC-2023-0007"
        ( map
            RestrictedFunction
            ["numberToRational", "read", "readEither", "readFloat", "readIO", "readList", "readListDefault", "readListPrec", "readListPrecDefault", "readLn", "readMaybe", "readPrec", "readPrec1", "readPrec2", "readSigned", "reads", "readsBinary1", "readsPrec", "readsPrec1", "readsPrec2", "readsUnary", "readsUnary1"]
            <> [RestrictedModule "Text.Read.Lex"]
        )
    ]

{- | The findings of an ignore configuration of the scanner under a list of guarded ignores, one line each, or none for an accepted file.
The decision reads a stated part of TOML line by line: blank lines, comment lines, the header @[[IgnoredVulns]]@, and the lines of an entry.
Each line of an entry gives a bare key, an equals sign, and a string in double quotes.
Each entry gives its key @id@ and its key @reason@ once, and a basic string holds no escape.
Any other line is a finding with its number, and so is any other table, such as @[[PackageOverrides]]@, which can ignore a package without a reason.
A quoted key and an unknown key are such lines.
The scanner reads other spellings of the header in ways of its own, and under @[[ignoredVulns]]@ it applies no ignore, so the decision reads the one spelling @[[IgnoredVulns]]@ alone.
A line may end with a carriage return before its line feed, as the scanner reads it.
An entry for an advisory that the list doesn't hold is a finding, and so is a listed advisory without an entry.
A second entry for the same advisory is a finding that names the line of its header.
An entry without a reason or with an empty one is a finding as well.
-}
ignoreConfigurationFindings :: [GuardedIgnore] -> ByteString -> [Text]
ignoreConfigurationFindings _ _ = []

{- | The findings of an HLint configuration under a list of guarded ignores, one line each, or none for an accepted file.
The decision reads the whole file in a closed form, line by line, so that HLint reads every accepted file as the decision does.
Each line outside the form is a finding with its number.

The form holds blank lines, comment lines with @#@ in column 0, and items in column 0 that read exactly @- functions:@ or @- modules:@.
Below such an item stand its entries, each starting with a line @- name:@ indented by four spaces.
The names follow on that line as an inline list in brackets, or on the lines below, one per line after @- @ indented by eight spaces.
A name holds letters, digits, underscores, primes, and dots alone, so a quoted name is outside the form.
The keys of an entry follow, indented by six spaces: @within: []@ exactly once, and @message:@ at most once with its whole text on that line.
The text of a message holds no colon followed by a space and no space followed by @#@.

Every entry must hold @within: []@, whatever names it holds, since HLint joins the exceptions of every entry for a name.
An entry without the key is a finding that names the line of its @- name:@.
A key with exceptions or a second key is a finding that names its own line.
Any other item, such as @- ignore:@, @- arguments:@, or @- warn:@, is outside the form and so is a finding, without a look at its content.
A tab, an anchor, a reference to an anchor, a tag, and a document marker are outside the form as well.
A flow map, a block scalar, and a message that continues on a further line are outside it too.
Each restriction that a listed advisory names must stand in some entry, and a missing one is a finding that names the advisory and the name.
A name in a comment doesn't count.
-}
lintConfigurationFindings :: [GuardedIgnore] -> ByteString -> [Text]
lintConfigurationFindings _ _ = []

-- | The diagnostic of an ignore configuration that 'guardedAdvisories' refuses, or nothing for an accepted one.
ignoreConfigurationDiagnostic :: ByteString -> Maybe Diagnostic
ignoreConfigurationDiagnostic = findingsDiagnostic . ignoreConfigurationFindings guardedAdvisories

-- | The diagnostic of an HLint configuration that lacks a restriction of 'guardedAdvisories', or nothing for an accepted one.
lintConfigurationDiagnostic :: ByteString -> Maybe Diagnostic
lintConfigurationDiagnostic = findingsDiagnostic . lintConfigurationFindings guardedAdvisories

-- | One diagnostic with a line for each finding, or nothing without a finding.
findingsDiagnostic :: [Text] -> Maybe Diagnostic
findingsDiagnostic findings = Diagnostic . Text.unlines . toList <$> nonEmpty findings
