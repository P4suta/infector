{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The rule for commit messages, which the hook for commit messages applies to the message of every commit.
module Infector.Policy.CommitMessage (
    CommitMessageDefect (..),
    commitMessageDefects,
    describeCommitMessageDefect,
    commitMessageDiagnostic,
) where

import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isDigit)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Infector.Policy.Gate (Diagnostic (Diagnostic))

-- | A broken rule of a commit message.
type CommitMessageDefect :: Type
data CommitMessageDefect
    = -- | The subject is empty.
      EmptySubject
    | -- | The subject has this many Unicode code points, more than 72.
      SubjectTooLong Int
    | -- | The subject's type, which isn't one of the types of Conventional Commits that the repository uses.
      UnknownType Text
    | -- | The text between the type and the colon, which isn't an optional scope followed by an optional @!@.
      InvalidScope Text
    | -- | The subject has no colon, or its first colon isn't followed by exactly one space.
      MissingSeparator
    | -- | The description after the colon is empty.
      EmptyDescription
    | -- | The line after the subject isn't empty.
      SecondLineNotEmpty
    deriving stock (Eq, Show)

{- | The defects of a commit message in the order of the constructors of 'CommitMessageDefect', or none when the message passes every rule.

Lines that start with @#@ don't count, whatever @core.commentChar@ says, and neither does anything from git's scissors line on.
That line is @# ------------------------ >8 ------------------------@, which @git commit --verbose@ writes before the diff.
The first line that counts is the subject, and the second one must be empty, or the message has 'SecondLineNotEmpty'.
A message whose first line is empty thus has an empty subject, although git drops leading empty lines when it stores a message.

Two kinds of subject that git writes itself pass the rule without any further check, the second line included.
A merge has a subject that starts with @Merge branch @, @Merge remote-tracking branch @, @Merge tag @, @Merge commit @, or @Merge pull request @.
A commit for autosquash has a subject that starts with the word @fixup@, @squash@, or @amend@, an exclamation mark, and a space.
The commit that it squashes into carries the checked message.
Only those prefixes count, so a subject that merely starts with the word @Merge@ gets no exemption.
Git's default subject of a revert, @Revert@ followed by the quoted subject, gets none either, so a revert takes the type @revert@.

An empty subject has 'EmptySubject', and the other rules of the subject don't apply to it.
A subject of more than 72 Unicode code points has 'SubjectTooLong' with its number of code points.
The head of the subject is the text before its first colon, or the whole subject when it has no colon.
The type is the head up to its first @(@ or @!@.
A type other than @build@, @chore@, @ci@, @docs@, @feat@, @fix@, @perf@, @refactor@, @revert@, @style@, and @test@ gives 'UnknownType' with that type.
After the type, the head may hold a scope in parentheses of one or more lowercase ASCII letters, ASCII digits, and hyphens, and then @!@.
Any other text there gives 'InvalidScope' with that text.
A subject without a colon has 'MissingSeparator'.
A subject whose first colon isn't followed by one space and then the end of the subject or a character other than a space has it as well.
When the subject has a colon, the description is the text after the colon without its leading spaces, and an empty description gives 'EmptyDescription'.
-}
commitMessageDefects :: Text -> [CommitMessageDefect]
commitMessageDefects message = case countedLines message of
    subject : rest
        | writtenByGit subject -> []
        | otherwise -> subjectDefects subject <> [SecondLineNotEmpty | secondLine : _ <- [rest], not (Text.null secondLine)]
    [] -> [EmptySubject]

-- | Whether git wrote the subject itself, for a merge or for a commit that autosquash folds into another.
writtenByGit :: Text -> Bool
writtenByGit subject = any (`Text.isPrefixOf` subject) gitPrefixes
  where
    gitPrefixes :: [Text]
    gitPrefixes = ["Merge branch ", "Merge remote-tracking branch ", "Merge tag ", "Merge commit ", "Merge pull request ", "fixup! ", "squash! ", "amend! "]

-- | The lines of a message that count, which are the lines before git's scissors line without the comment lines.
countedLines :: Text -> [Text]
countedLines = filter (not . Text.isPrefixOf "#") . takeWhile (/= scissorsLine) . Text.lines

-- | The line that @git commit --verbose@ writes before the diff, from which on git drops the rest of the message.
scissorsLine :: Text
scissorsLine = "# ------------------------ >8 ------------------------"

-- | The defects of the subject alone.
subjectDefects :: Text -> [CommitMessageDefect]
subjectDefects subject
    | Text.null subject = [EmptySubject]
    | otherwise =
        [SubjectTooLong (Text.length subject) | Text.length subject > maximumSubjectLength]
            <> [UnknownType commitType | commitType `notElem` commitTypes]
            <> [InvalidScope qualifier | not (validQualifier qualifier)]
            <> [MissingSeparator | not (separated fromColon)]
            <> [EmptyDescription | Just afterColon <- [Text.stripPrefix ":" fromColon], Text.null (Text.dropWhile (== ' ') afterColon)]
  where
    -- The text before the first colon, or the whole subject without one, and the text from that colon on.
    subjectHead :: Text
    fromColon :: Text
    (subjectHead, fromColon) = Text.break (== ':') subject

    commitType :: Text
    qualifier :: Text
    (commitType, qualifier) = Text.break (`elem` ['(', '!']) subjectHead

-- | Whether the text between the type and the colon is an optional scope in parentheses followed by an optional @!@.
validQualifier :: Text -> Bool
validQualifier qualifier = case Text.stripPrefix "(" qualifier of
    Nothing -> qualifier `elem` ["", "!"]
    Just afterOpening -> case Text.span isScopeCharacter afterOpening of
        (scope, afterScope) -> not (Text.null scope) && afterScope `elem` [")", ")!"]
  where
    isScopeCharacter :: Char -> Bool
    isScopeCharacter character = isAsciiLower character || isDigit character || character == '-'

-- | Whether the text from the subject's first colon on is the colon and one space, followed by nothing or by a character other than a space.
separated :: Text -> Bool
separated fromColon = maybe False (not . Text.isPrefixOf " ") (Text.stripPrefix ": " fromColon)

-- | The most Unicode code points that a subject may have.
maximumSubjectLength :: Int
maximumSubjectLength = 72

-- | The types of Conventional Commits that the repository uses.
commitTypes :: [Text]
commitTypes = ["build", "chore", "ci", "docs", "feat", "fix", "perf", "refactor", "revert", "style", "test"]

-- | One line that explains a defect, with the number of code points of a long subject and the text of an unknown type or an invalid scope.
describeCommitMessageDefect :: CommitMessageDefect -> Text
describeCommitMessageDefect defect = case defect of
    EmptySubject -> "the subject is empty"
    SubjectTooLong size -> "the subject has " <> Text.pack (show size) <> " code points, more than " <> Text.pack (show maximumSubjectLength)
    UnknownType commitType -> "the type " <> quoted commitType <> " isn't one of " <> Text.intercalate ", " commitTypes
    InvalidScope qualifier -> quoted qualifier <> " after the type isn't a scope of lowercase letters, digits, and hyphens in parentheses and an optional !"
    MissingSeparator -> "the subject needs a colon after the type, followed by exactly one space"
    EmptyDescription -> "the description after the colon is empty"
    SecondLineNotEmpty -> "the line after the subject isn't empty"
  where
    quoted :: Text -> Text
    quoted text = "\"" <> text <> "\""

{- | The diagnostic of the bytes of a commit message file, one line for each defect, or nothing when the message passes every rule.
Bytes that aren't UTF-8 count with each invalid sequence replaced by the replacement character.
-}
commitMessageDiagnostic :: ByteString -> Maybe Diagnostic
commitMessageDiagnostic bytes =
    Diagnostic . Text.unlines . map describeCommitMessageDefect . toList <$> nonEmpty (commitMessageDefects (decodeUtf8Lenient bytes))
