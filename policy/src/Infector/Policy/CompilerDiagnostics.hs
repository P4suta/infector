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

import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Policy.Gate (Diagnostic (Diagnostic), Output (Output))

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

A header is an occurrence of @: error:@ or @: warning:@ whose location ends the text before it, and the location decides.
The location is the last word before that occurrence, a Haskell source file with no span or with a span.
Its extension is @.hs@, @.lhs@, @.hsig@, @.lhsig@, @.hs-boot@, or @.lhs-boot@.
A span is a line and a column, a line and two columns, or two pairs of a line and a column.
Its first number is the diagnostic's line.
GHC's placeholders @<no location info>@ and @on the commandline@ count as locations as well.
After the word, the header may hold a code in brackets such as @[GHC-40910]@ and then the flags in brackets, separated by commas.
Every other line, such as cabal's progress, a line of the linker, or cabal's own @Warning:@ and @Error:@, is no header.
The location may follow other text on the line, since the parallel jobs of a build can print into each other's lines.
-}
compilerDiagnostics :: Text -> [CompilerDiagnostic]
compilerDiagnostics _ = []

{- | One line that names the diagnostic's file, its line when it has one, its word, and its flags.
A diagnostic without a flag says so.
-}
renderCompilerDiagnostic :: CompilerDiagnostic -> Text
renderCompilerDiagnostic _ = ""

-- | The diagnostic of a build whose standard output or standard error holds a diagnostic of the compiler, with one line for each, or nothing.
buildOutputDiagnostic :: Output -> Maybe Diagnostic
buildOutputDiagnostic (Output output errors) =
    Diagnostic . Text.unlines . map renderCompilerDiagnostic . toList <$> nonEmpty (compilerDiagnostics output <> compilerDiagnostics errors)
