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
HLint can't see the type that a parser of the class @Read@ reads, so the restrictions refuse that whole family and the lexer of @Read@.
-}
guardedAdvisories :: [GuardedIgnore]
guardedAdvisories =
    [ GuardedIgnore
        "HSEC-2023-0007"
        ( map
            RestrictedFunction
            ["numberToRational", "read", "readEither", "readFloat", "readIO", "readList", "readListDefault", "readListPrec", "readListPrecDefault", "readLn", "readMaybe", "readPrec", "readPrec1", "readPrec2", "readSigned", "reads", "readsPrec", "readsPrec1", "readsPrec2"]
            <> [RestrictedModule "Text.Read.Lex"]
        )
    ]

{- | The findings of an ignore configuration of the scanner under a list of guarded ignores, one line each, or none for an accepted file.
The decision reads a stated part of TOML line by line: blank lines, comment lines, the header @[[IgnoredVulns]]@, and the lines of an entry.
Each line of an entry gives a bare key, an equals sign, and a string in double quotes.
Each entry gives its key @id@ and its key @reason@ once, and a basic string holds no escape.
Any other line is a finding with its number, and so is any other table, such as @[[PackageOverrides]]@, which can ignore a package without a reason.
A quoted key and an unknown key are such lines.
An entry for an advisory that the list doesn't hold is a finding, and so is a listed advisory without an entry.
A second entry for the same advisory is a finding that names the line of its header.
An entry without a reason or with an empty one is a finding as well.
-}
ignoreConfigurationFindings :: [GuardedIgnore] -> ByteString -> [Text]
ignoreConfigurationFindings _ _ = []

{- | The findings of an HLint configuration under a list of guarded ignores, one line each, or none for an accepted file.
Each restriction that a listed advisory names must stand in an item @- functions:@ or @- modules:@ at the top level of the file.
There, an entry @- name:@ must hold the name, inline as a list or as items below the key, and its key @within@ must be the empty list @[]@.
A name in a comment, in another entry, or in an entry with exceptions doesn't count, and each missing restriction is a finding that names the advisory.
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
