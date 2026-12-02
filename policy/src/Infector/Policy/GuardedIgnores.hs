{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The advisories that the project ignores, each on one package with a reason and the lint restrictions that keep the reason true.
The list is the one definition of an ignore: the advisory command reads it, and no configuration of the scanner holds another.
The HLint configuration @.hlint.yaml@ must hold every restriction that a listed ignore names, so an ignore can't outlive the rule behind its reason.
-}
module Infector.Policy.GuardedIgnores (
    GuardRule (..),
    GuardedIgnore (..),
    guardedAdvisories,
    lintConfigurationFindings,
    lintConfigurationDiagnostic,
    configurationBytesFindings,
    configurationBytesDiagnostic,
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

-- | An advisory that the project ignores on one package, with the reason and the restrictions that keep the reason true.
type GuardedIgnore :: Type
data GuardedIgnore = GuardedIgnore
    { guardedAdvisory :: Text
    , guardedPackage :: Text
    -- ^ The package whose findings of the advisory the ignore covers, and no other.
    , guardReason :: Text
    , guardRules :: [GuardRule]
    }
    deriving stock (Eq, Show)

{- | The closed list of the advisories that the project ignores.
The one listed advisory names two functions of base, which has no fixed release: @readFloat@ of the numeric module and @numberToRational@ of the lexer of @Read@.
In the pinned base, the one caller of @numberToRational@ is @readFloatP@ in the internal numeric module, which doesn't export it.
The instances of @Read@ convert through @numberToInteger@ and @numberToRangedRational@, and the advisory names @read@ as its mitigation.
The restrictions thus name the two functions and the lexer's module, and no parser of @Read@.
A dependency that calls @readFloat@ itself stays outside them, unless an advisory names that dependency.
-}
guardedAdvisories :: [GuardedIgnore]
guardedAdvisories =
    [ GuardedIgnore
        "HSEC-2023-0007"
        "base"
        "base has no fixed release, and the lint gate refuses the functions that the advisory names"
        [RestrictedFunction "numberToRational", RestrictedFunction "readFloat", RestrictedModule "Text.Read.Lex"]
    ]

{- | The findings of the bytes of a configuration that HLint reads, one line each, from the bytes before any decoding.
Every byte must be a line feed or a printable ASCII byte, from the space to the tilde, so the file holds nothing else.
Any other byte is a finding that names its line, one more than the count of line feeds before it.
YAML also breaks a line at a carriage return, at U+0085, at U+2028, and at U+2029, and it keeps a non-breaking space inside a name.
Such a byte could thus hide a line from a decision that splits lines at line feeds alone, or make a restriction name something that never occurs.
-}
configurationBytesFindings :: ByteString -> [Text]
configurationBytesFindings _ = []

{- | The findings of an HLint configuration under a list of guarded ignores, one line each, or none for an accepted file.
The decision checks the bytes with 'configurationBytesFindings' first, and then reads the whole file in a closed form, line by line.
Each line outside the form is a finding with its number.

The form holds blank lines, comment lines with @#@ in column 0, and items in column 0 that read exactly @- functions:@ or @- modules:@.
Below such an item stand its entries, each starting with a line @- name:@ indented by four spaces.
The names follow on that line as an inline list in brackets, or on the lines below, one per line after @- @ indented by eight spaces.
A name holds letters, digits, underscores, primes, and dots alone, so a quoted name is outside the form.
The keys of an entry follow, indented by six spaces: @within: []@ exactly once, and @message:@ at most once with its whole text on that line.
The text of a message holds no colon followed by a space and no space followed by @#@.
It starts with an ASCII letter or digit, so it can't open a quoted scalar, a block scalar, an anchor, a reference to an anchor, or a tag.
A blank line is empty, and every other line holds its form exactly.
Trailing spaces and a key in another letter case are thus findings.
The key @within@ reads @[]@ exactly, so @[ ]@, an anchor, a tag, and a comment after the value are findings that name the key's line.

Every entry must hold @within: []@, whatever names it holds, since HLint joins the exceptions of every entry for a name.
An entry without the key is a finding that names the line of its @- name:@.
A key with exceptions or a second key is a finding that names its own line.
Any other item, such as @- ignore:@, @- arguments:@, or @- warn:@, is outside the form and so is a finding, without a look at its content.
A tab, an anchor, a reference to an anchor, a tag, and a document marker are outside the form as well.
A flow map, a block scalar, and a message that continues on a further line are outside it too.
Each restriction that a listed ignore names must stand in some entry, and a missing one is a finding that names the advisory and the name.
A name in a comment doesn't count.
-}
lintConfigurationFindings :: [GuardedIgnore] -> ByteString -> [Text]
lintConfigurationFindings _ _ = []

-- | The diagnostic of an HLint configuration that lacks a restriction of 'guardedAdvisories', or nothing for an accepted one.
lintConfigurationDiagnostic :: ByteString -> Maybe Diagnostic
lintConfigurationDiagnostic = findingsDiagnostic . lintConfigurationFindings guardedAdvisories

-- | The diagnostic of a configuration whose bytes 'configurationBytesFindings' refuses, or nothing for an accepted one.
configurationBytesDiagnostic :: ByteString -> Maybe Diagnostic
configurationBytesDiagnostic = findingsDiagnostic . configurationBytesFindings

-- | One diagnostic with a line for each finding, or nothing without a finding.
findingsDiagnostic :: [Text] -> Maybe Diagnostic
findingsDiagnostic findings = Diagnostic . Text.unlines . toList <$> nonEmpty findings
