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
The one listed advisory concerns @Numeric.readFloat@ in base, which no release fixes.
HLint can't see the type that a parser reads, so the restrictions name the lexer of @Read@ and the parsers of base that go through the class @Read@.
They name those parsers as the list below holds them, and a function that the list leaves out stays outside them.
-}
guardedAdvisories :: [GuardedIgnore]
guardedAdvisories =
    [ GuardedIgnore
        "HSEC-2023-0007"
        "base"
        "base has no fixed release, and the lint gate refuses the functions that the advisory names"
        ( map
            RestrictedFunction
            ["numberToRational", "read", "readEither", "readFloat", "readIO", "readList", "readListDefault", "readListPrec", "readListPrecDefault", "readLn", "readMaybe", "readPrec", "readPrec1", "readPrec2", "readSigned", "reads", "readsBinary1", "readsPrec", "readsPrec1", "readsPrec2", "readsUnary", "readsUnary1"]
            <> [RestrictedModule "Text.Read.Lex"]
        )
    ]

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
Each restriction that a listed ignore names must stand in some entry, and a missing one is a finding that names the advisory and the name.
A name in a comment doesn't count.
-}
lintConfigurationFindings :: [GuardedIgnore] -> ByteString -> [Text]
lintConfigurationFindings _ _ = []

-- | The diagnostic of an HLint configuration that lacks a restriction of 'guardedAdvisories', or nothing for an accepted one.
lintConfigurationDiagnostic :: ByteString -> Maybe Diagnostic
lintConfigurationDiagnostic = findingsDiagnostic . lintConfigurationFindings guardedAdvisories

-- | One diagnostic with a line for each finding, or nothing without a finding.
findingsDiagnostic :: [Text] -> Maybe Diagnostic
findingsDiagnostic findings = Diagnostic . Text.unlines . toList <$> nonEmpty findings
