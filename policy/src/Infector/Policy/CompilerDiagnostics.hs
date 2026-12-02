{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The diagnostics of the compiler among the lines of a build's output.
GHC 9.14.1 prints a missed specialisation as an error under @-Werror@ and still exits with status 0, so the status of a build can't show every diagnostic.
-}
module Infector.Policy.CompilerDiagnostics (
    Severity (..),
    CompilerDiagnostic (..),
    compilerDiagnostics,
    renderCompilerDiagnostic,
    buildOutputDiagnostic,
) where

import Control.Applicative ((<|>))
import Data.Char (isDigit, isSpace)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (sortOn)
import Data.List.NonEmpty (nonEmpty)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Policy.Gate (Diagnostic (Diagnostic), Output (Output))
import Text.Read (readMaybe)

-- | The word of a diagnostic's header.
type Severity :: Type
data Severity = CompilerError | CompilerWarning
    deriving stock (Eq, Show)

-- | The header of one diagnostic of the compiler, as the build printed it.
type CompilerDiagnostic :: Type
data CompilerDiagnostic = CompilerDiagnostic
    { diagnosticLocation :: Text
    -- ^ The source file as GHC printed it, or GHC's placeholder for a diagnostic without a file.
    , diagnosticLine :: Maybe Int
    -- ^ The first line of the diagnostic's span, or nothing for a diagnostic without one.
    , diagnosticSeverity :: Severity
    , diagnosticFlags :: [Text]
    -- ^ The flags in the bracket of the header, such as @-Wmissed-specialisations@ and @Werror=missed-specialisations@, in order.
    }
    deriving stock (Eq, Show)

{- | The header of every diagnostic of the compiler among these lines, in order.

The decision first removes every terminal escape sequence, since GHC with forced colours writes them inside the header.
It removes the three kinds that 'withoutEscapes' states: control sequences, operating system commands, and any other escape of one further character.
The recorded build holds control sequences alone, and the decision removes the other two kinds so that a header that they split still counts.
A header is an occurrence of @: error:@ or @: warning:@ whose location ends the text before it, and the location decides.
The location is the last word before that occurrence, a source file with no span or with a span.
Its extension is that of a Haskell source, @.hs@, @.lhs@, @.hsig@, @.lhsig@, @.hs-boot@, or @.lhs-boot@.
It may also be that of a preprocessor's source, @.hsc@, @.chs@, @.x@, @.y@, @.ly@, @.cpphs@, or @.gc@, which the policy states once.
The core of @infector@ names the same preprocessors for its mutable sources, and the policy package doesn't depend on it.
A span is a line and a column, a line and two columns, or two pairs of a line and a column.
Its first number is the diagnostic's line.
GHC's placeholders @<no location info>@ and @on the commandline@ count as locations as well.
After the word, the header may hold a code in brackets such as @[GHC-40910]@ and then the flags in brackets, separated by commas.
Every other line, such as cabal's progress, a line of the linker, or cabal's own @Warning:@ and @Error:@, is no header.
The location may follow other text on the line, such as the output of another job of a parallel build, when a space separates that text from the file.
Text that touches the file with no space between becomes part of the file's name.
The decision promises no header when such text holds a colon, as in @details):src\/A.hs:3:5: error:@.
-}
compilerDiagnostics :: Text -> [CompilerDiagnostic]
compilerDiagnostics = concatMap (lineDiagnostics . withoutEscapes) . Text.lines

-- | The headers on one line in the order of their places.
lineDiagnostics :: Text -> [CompilerDiagnostic]
lineDiagnostics line =
    mapMaybe
        snd
        ( sortOn
            fst
            [ (Text.length before, header severity before rest)
            | (marker, severity) <- [(": error:", CompilerError), (": warning:", CompilerWarning)]
            , (before, found) <- Text.breakOnAll marker line
            , let rest = Text.drop (Text.length marker) found
            ]
        )

{- | The header whose location ends this text, with the word and the rest of the line after the marker.
The location is one of GHC's placeholders, or else the last word, which must be a file with one of 'sourceExtensions' and no span or a span.
Such a file is a Haskell source or the source of a preprocessor.
-}
header :: Severity -> Text -> Text -> Maybe CompilerDiagnostic
header severity before rest = case [placeholder | placeholder <- placeholders, placeholder `Text.isSuffixOf` before] of
    placeholder : _ -> Just (CompilerDiagnostic placeholder Nothing severity flags)
    [] -> do
        let (file, afterFile) = Text.breakOn ":" (Text.takeWhileEnd (not . isSpace) before)
        if any (`Text.isSuffixOf` file) sourceExtensions && file `notElem` sourceExtensions
            then (\firstLine -> CompilerDiagnostic file firstLine severity flags) <$> spanLine afterFile
            else Nothing
  where
    flags :: [Text]
    flags = headerFlags rest

-- | GHC's placeholders for the location of a diagnostic without a file.
placeholders :: [Text]
placeholders = ["<no location info>", "on the commandline"]

-- | The extensions of a diagnostic's file: those of a Haskell source, and those of a preprocessor's source.
sourceExtensions :: [Text]
sourceExtensions = haskellExtensions <> preprocessorExtensions

haskellExtensions :: [Text]
haskellExtensions = [".hs", ".lhs", ".hsig", ".lhsig", ".hs-boot", ".lhs-boot"]

-- | The extensions of the preprocessors' sources, stated once in the policy.
preprocessorExtensions :: [Text]
preprocessorExtensions = [".hsc", ".chs", ".x", ".y", ".ly", ".cpphs", ".gc"]

{- | The text of one line without its terminal escape sequences.
A control sequence is the escape, @[@, its parameter and intermediate bytes, and one final byte.
A control sequence that the end of the line cuts short loses the parameter and intermediate bytes that the line still holds, and the text before it stays.
An operating system command is the escape, @]@, and its text up to the first bell or the first escape with a backslash on the line.
Its terminator goes with it, and an escape with another character inside that text doesn't end the command.
Without such a terminator on the line, the escape and @]@ count as any other escape, so the two go and the decision reads on through the rest of the line.
Without a terminator, the command thus doesn't remove the rest of its line, but that doesn't keep every header there.
Text of such a command that touches a header's file with no space between and holds a colon leaves no header.
The measured example is the escape, @]8@, two semicolons, and @file:\/\/\/work\/A.hssrc\/A.hs:3:5: error: [GHC-83865]@.
Any other escape sequence is the escape and the character after it.
-}
withoutEscapes :: Text -> Text
withoutEscapes text = case Text.breakOn "\ESC" text of
    (before, rest)
        | Text.null rest -> before
        | otherwise -> before <> withoutEscapes (afterEscape (Text.drop 1 rest))
  where
    afterEscape :: Text -> Text
    afterEscape sequenceText = case Text.uncons sequenceText of
        Just ('[', control) -> Text.drop 1 (Text.dropWhile (\character -> character >= ' ' && character <= '?') control)
        Just (']', command) -> fromMaybe command (afterTerminator command)
        Just (_, after) -> after
        Nothing -> ""

    afterTerminator :: Text -> Maybe Text
    afterTerminator command = case Text.uncons (Text.dropWhile (\character -> character /= '\a' && character /= '\ESC') command) of
        Just ('\ESC', after) -> Text.stripPrefix "\\" after <|> afterTerminator after
        Just (_, after) -> Just after
        Nothing -> Nothing

{- | The diagnostic's line from the text that follows the file, which is empty or a colon and a span, or nothing when it's neither.
A span is a line and a column, a line and two columns, or two pairs of a line and a column in parentheses.
-}
spanLine :: Text -> Maybe (Maybe Int)
spanLine afterFile
    | Text.null afterFile = Just Nothing
    | otherwise = case Text.splitOn ":" (Text.drop 1 afterFile) of
        [lineText, columns] | number lineText && (number columns || columnRange columns) -> Just (readNumber lineText)
        [pairs] -> case Text.splitOn ")-(" pairs of
            [start, end] | Just startPair <- Text.stripPrefix "(" start, Just endPair <- Text.stripSuffix ")" end, pair startPair, pair endPair -> Just (readNumber (Text.takeWhile (/= ',') startPair))
            _ -> Nothing
        _ -> Nothing
  where
    number :: Text -> Bool
    number text = not (Text.null text) && Text.all isDigit text

    columnRange :: Text -> Bool
    columnRange columns = case Text.splitOn "-" columns of
        [first, lastColumn] -> number first && number lastColumn
        _ -> False

    pair :: Text -> Bool
    pair text = case Text.splitOn "," text of
        [first, second] -> number first && number second
        _ -> False

    readNumber :: Text -> Maybe Int
    readNumber = readMaybe . Text.unpack

-- | The flags after the header's word: the bracket after an optional bracket with a code such as @[GHC-40910]@, split at its commas.
headerFlags :: Text -> [Text]
headerFlags rest = case bracketed (Text.stripStart rest) of
    Just (code, after) | "GHC-" `Text.isPrefixOf` code -> maybe [] (flagsOf . fst) (bracketed (Text.stripStart after))
    Just (flags, _) -> flagsOf flags
    Nothing -> []
  where
    bracketed :: Text -> Maybe (Text, Text)
    bracketed text = do
        inside <- Text.stripPrefix "[" text
        let (content, after) = Text.breakOn "]" inside
        (content,) <$> Text.stripPrefix "]" after

    flagsOf :: Text -> [Text]
    flagsOf = filter (not . Text.null) . map Text.strip . Text.splitOn ","

{- | One line that names the diagnostic's file, its line when it has one, its word, and its flags.
A diagnostic without a flag says so.
-}
renderCompilerDiagnostic :: CompilerDiagnostic -> Text
renderCompilerDiagnostic (CompilerDiagnostic location firstLine severity flags) =
    location <> maybe "" (\lineNumber -> ":" <> Text.pack (show lineNumber)) firstLine <> ": " <> word <> flagText
  where
    word :: Text
    word = case severity of
        CompilerError -> "error"
        CompilerWarning -> "warning"

    flagText :: Text
    flagText = case flags of
        [] -> " without a flag"
        _ -> " [" <> Text.intercalate ", " flags <> "]"

-- | The diagnostic of a build whose standard output or standard error holds a diagnostic of the compiler, with one line for each, or nothing.
buildOutputDiagnostic :: Output -> Maybe Diagnostic
buildOutputDiagnostic (Output output errors) =
    Diagnostic . Text.unlines . map renderCompilerDiagnostic . toList <$> nonEmpty (compilerDiagnostics output <> compilerDiagnostics errors)
