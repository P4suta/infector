{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The part of infector's native JSON report that the end-to-end tests read.
The decoders ignore every field that they don't name, so a report with more fields still decodes.
-}
module NativeReport (
    Report (..),
    SuiteRecord (..),
    Summary (..),
    ReportedFile (..),
    Mutant (..),
    SourceSpan (..),
    MutantStatus (..),
    readReport,
) where

import Data.Aeson (FromJSON (parseJSON), eitherDecodeFileStrict, withObject, withText, (.!=), (.:), (.:?))
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Text (Text)
import System.Directory (doesFileExist)

-- | A whole report.
type Report :: Type
data Report = Report
    { reportFormat :: Text
    -- ^ The name of the format, @infector-report@.
    , reportFormatNumber :: Int
    , reportSuites :: [SuiteRecord]
    , reportSummary :: Summary
    , reportFiles :: [ReportedFile]
    }
    deriving stock (Eq, Show)

-- | A test suite of the campaign and how to run it outside cabal.
type SuiteRecord :: Type
data SuiteRecord = SuiteRecord
    { suiteId :: Text
    -- ^ The suite's cabal target, such as @layout:test:layout-test@.
    , suiteExecutable :: FilePath
    , suiteWorkingDirectory :: FilePath
    , suiteCabalEnvironment :: Map Text Text
    -- ^ The variables that cabal added or changed for the suite.
    }
    deriving stock (Eq, Show)

-- | The number of mutants with each result, and the exit status of the campaign.
type Summary :: Type
data Summary = Summary
    { summaryKilled :: Int
    , summarySurvived :: Int
    , summaryNotReached :: Int
    , summaryNotActivated :: Int
    , summaryTimeout :: Int
    , summaryOutputLimit :: Int
    , summaryIgnored :: Int
    , summaryExitCode :: Int
    }
    deriving stock (Eq, Show)

-- | A mutable source file and its mutants.
type ReportedFile :: Type
data ReportedFile = ReportedFile
    { reportedPath :: FilePath
    -- ^ The path relative to the project root.
    , reportedMutants :: [Mutant]
    }
    deriving stock (Eq, Show)

-- | One mutant and its result.
type Mutant :: Type
data Mutant = Mutant
    { mutantId :: Text
    , mutantOperator :: Text
    , mutantVariant :: Text
    , mutantSpan :: SourceSpan
    , mutantOriginal :: Text
    , mutantReplacement :: Text
    , mutantStatus :: MutantStatus
    , mutantRuns :: Map Text MutantStatus
    }
    deriving stock (Eq, Show)

-- | A source span with 1-based lines and columns as GHC reports them, whose end column lies one past the last character.
type SourceSpan :: Type
data SourceSpan = SourceSpan
    { spanStartLine :: Int
    , spanStartColumn :: Int
    , spanEndLine :: Int
    , spanEndColumn :: Int
    }
    deriving stock (Eq, Ord, Show)

-- | The result of one mutant.
type MutantStatus :: Type
data MutantStatus
    = Killed
    | Survived
    | NotReached
    | NotActivated
    | Timeout
    | OutputLimit
    | Ignored
    | Equivalent
    | Duplicate
    deriving stock (Eq, Ord, Show)

instance FromJSON Report where
    parseJSON = withObject "report" $ \report ->
        Report
            <$> report .: "format"
            <*> report .: "format-number"
            <*> report .: "suites"
            <*> report .: "summary"
            <*> report .: "files"

instance FromJSON SuiteRecord where
    parseJSON = withObject "suite" $ \suite ->
        SuiteRecord
            <$> suite .: "id"
            <*> suite .: "executable"
            <*> suite .: "working-directory"
            <*> suite .: "cabal-environment"

instance FromJSON Summary where
    parseJSON = withObject "summary" $ \summary ->
        Summary
            <$> summary .: "killed"
            <*> summary .: "survived"
            <*> summary .: "not-reached"
            <*> summary .: "not-activated"
            <*> summary .: "timeout"
            <*> summary .: "output-limit"
            <*> summary .: "ignored"
            <*> summary .: "exit-code"

instance FromJSON ReportedFile where
    parseJSON = withObject "file" $ \file ->
        ReportedFile
            <$> file .: "path"
            <*> file .: "mutants"

instance FromJSON Mutant where
    parseJSON = withObject "mutant" $ \mutant ->
        Mutant
            <$> mutant .: "id"
            <*> mutant .: "operator"
            <*> mutant .: "variant"
            <*> mutant .: "span"
            <*> mutant .: "original"
            <*> mutant .: "replacement"
            <*> mutant .: "status"
            <*> mutant .:? "runs" .!= mempty

instance FromJSON SourceSpan where
    parseJSON = withObject "span" $ \sourceSpan ->
        SourceSpan
            <$> sourceSpan .: "start-line"
            <*> sourceSpan .: "start-column"
            <*> sourceSpan .: "end-line"
            <*> sourceSpan .: "end-column"

instance FromJSON MutantStatus where
    parseJSON = withText "status" $ \case
        "killed" -> pure Killed
        "survived" -> pure Survived
        "not-reached" -> pure NotReached
        "not-activated" -> pure NotActivated
        "timeout" -> pure Timeout
        "output-limit" -> pure OutputLimit
        "ignored" -> pure Ignored
        "equivalent" -> pure Equivalent
        "duplicate" -> pure Duplicate
        unknown -> fail ("unknown status " <> show unknown)

-- | Reads the report at a path, or says why no report could be read there.
readReport :: FilePath -> IO (Either String Report)
readReport path = do
    present <- doesFileExist path
    if present
        then either (Left . (("cannot decode the report " <> path <> ": ") <>)) Right <$> eitherDecodeFileStrict path
        else pure (Left ("no report exists at " <> path))
