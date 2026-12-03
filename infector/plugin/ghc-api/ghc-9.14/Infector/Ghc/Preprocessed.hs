{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Match logical source lines to physical positions in GHC's input.
module Infector.Ghc.Preprocessed (SourceBuffer, sourceBuffer, positionFailure, confirmsReplacement) where

import Control.Monad (guard)
import Data.ByteString qualified as Bytes
import Data.Char (isSpace)
import Data.Kind (Type)
import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import GHC.Driver.Env (HscEnv (hsc_logger, hsc_tmpfs, hsc_unit_env))
import GHC.Driver.Session (DynFlags (includePaths, tmpDir), IncludeSpecs (includePathsQuote))
import GHC.SysTools.Cpp (CppOpts (CppOpts), doCpp)
import GHC.SysTools.Tasks (SourceCodePreprocessor (SCPHsCpp))
import GHC.Utils.TmpFs (TempFileLifetime (TFL_CurrentModule), newTempName)
import Infector.Protocol.MutantIdentity (SourceSpan, sourceSpan, spanStartLine)
import Infector.Protocol.SourceText (SourceText, patchLine, patchSpan, spanOffsets)
import System.FilePath (takeDirectory)
import Text.Read (readMaybe)

type SourceBuffer :: Type
data SourceBuffer = Original | Unmapped | Preprocessed [Line] LinePositions
    deriving stock (Show)

-- | A repeated logical line has no unique physical position.
type LinePositions :: Type
type LinePositions = Map (Text, Int) (Maybe (Int, Text))

type MappedToken :: Type
data MappedToken = MappedToken (Int, Int) Text Text

type Line :: Type
data Line = Line Text Int Text deriving stock (Eq, Show)

sourceBuffer :: Bool -> Text -> Maybe Text -> SourceBuffer
sourceBuffer cpp original buffer = case buffer of
    Just contents | not cpp && contents == original -> Original
    Just contents
        | cpp ->
            let rows = locatedLines contents
                positions = Map.fromListWith (\_ _ -> Nothing) [((file, number), Just (offset, row)) | (offset, Line file number row) <- rows]
             in Preprocessed (map snd rows) positions
    _ -> Unmapped

-- | Keep the actual lines in emission order, including their coordinates across includes.
locatedLines :: Text -> [(Int, Line)]
locatedLines = catMaybes . snd . mapAccumL step (0, "", 1) . Text.splitOn "\n"
  where
    step (offset, file, number) row =
        let next = offset + Text.length row + 1
         in case marker row of
                Just (n, path) -> ((next, path, n), Nothing)
                Nothing -> ((next, file, number + 1), Just (offset, Line file number row))

marker :: Text -> Maybe (Int, Text)
marker row = do
    directive <- Text.stripPrefix "#" row
    let (digits, rest) = Text.break isSpace (Text.stripStart directive)
    number <- readMaybe (Text.unpack digits)
    case reads (Text.unpack (Text.stripStart rest)) of
        [(path, _)] -> Just (number, Text.pack path)
        _ -> Nothing

positionFailure :: SourceBuffer -> SourceText -> Text -> SourceSpan -> Maybe (Int, Int) -> Text -> Maybe Text
positionFailure buffer source file site offsets original = case buffer of
    Original
        | Just actual <- offsets, Just actual == spanOffsets source site -> Nothing
        | otherwise -> Just "displaced"
    Unmapped -> Just "preprocessed"
    Preprocessed _ positions
        | Just (MappedToken actual _ _) <- mappedToken positions source file site original, offsets == Just actual -> Nothing
        | otherwise -> Just "preprocessed"

-- | Keep the emitted text on each side of a source token with the same offsets and adjacent characters.
mappedToken :: LinePositions -> SourceText -> Text -> SourceSpan -> Text -> Maybe MappedToken
mappedToken positions source file site original = do
    let number = spanStartLine site
    (offset, emitted) <- Map.findWithDefault Nothing (file, number) positions
    (written, _) <- patchLine source site original original
    start <- either (const Nothing) Just (sourceSpan number 1 number 1)
    (lineStart, _) <- spanOffsets source start
    (a, b) <- spanOffsets source site
    let startIndex = a - lineStart
        endIndex = b - lineStart
        (prefix, rest) = Text.splitAt startIndex emitted
        (token, suffix) = Text.splitAt (b - a) rest
    guard (token == original)
    guard (Text.takeEnd 1 prefix == Text.takeEnd 1 (Text.take startIndex written))
    guard (Text.take 1 suffix == Text.take 1 (Text.drop endIndex written))
    pure (MappedToken (offset + startIndex, offset + endIndex) prefix suffix)

-- | Reproduce the edit with the compiler's CPP configuration before embedding it.
confirmsReplacement :: SourceBuffer -> HscEnv -> DynFlags -> Text -> SourceText -> SourceSpan -> Text -> Text -> IO Bool
confirmsReplacement (Preprocessed rows positions) env flags file source site original replacement
    | Right edited <- patchSpan source site original replacement
    , Just (MappedToken _ prefix suffix) <- mappedToken positions source file site original = do
        let logger = hsc_logger env
            temps = hsc_tmpfs env
            temporary = newTempName logger temps (tmpDir flags) TFL_CurrentModule
            includes = includePaths flags
            options = flags{includePaths = includes{includePathsQuote = takeDirectory (Text.unpack file) : includePathsQuote includes}}
        input <- temporary "hs"
        output <- temporary "hspp"
        Bytes.writeFile input (encodeUtf8 ("#line 1 " <> Text.pack (show (Text.unpack file)) <> "\n" <> edited))
        doCpp logger temps options (hsc_unit_env env) (CppOpts SCPHsCpp True) input output
        processed <- decodeUtf8' <$> Bytes.readFile output
        let patched line@(Line path number _)
                | path == file && number == spanStartLine site = Line path number (prefix <> replacement <> suffix)
                | otherwise = line
        -- GHC creates a fresh macro header for each pass, with empty output lines.
        let comparable line@(Line path number row)
                | path /= file && Text.null row = Line "" number row
                | otherwise = line
        pure (fmap (map (comparable . snd) . locatedLines) processed == Right (map (comparable . patched) rows))
    | otherwise = pure False
confirmsReplacement Original _ _ _ _ _ _ _ = pure True
confirmsReplacement Unmapped _ _ _ _ _ _ _ = pure False
