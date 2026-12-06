{-# LANGUAGE DerivingStrategies #-}

{- | A source file's text, the text that a source span covers in it, and the text with a replacement at a span, by the positions that GHC reports.
Lines and columns start at 1, and only a line feed starts a line.
Each code point advances the column by one, also outside the Basic Multilingual Plane.
A carriage return, a form feed, and a vertical tab each count as one column.
A tab moves to the next tab stop, and the tab stops lie 8 columns apart, at the columns 9, 17, 25, and onward.
-}
module Infector.Protocol.SourceText (
    SourceText,
    sourceText,
    sourceContents,
    spanText,
    spanOffsets,
    spanUtf16Columns,
    characterAfter,
    spanContext,
    PatchRefusal (..),
    patchSpan,
    patchLine,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (scanl')
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Infector.Protocol.MutantIdentity (SourceSpan, spanEndColumn, spanEndLine, spanStartColumn, spanStartLine)

{- | A source file's text, prepared for lookups by line, so that finding the text or the offsets of a span never scans the whole file.
It holds the lines without their line feeds, and for each line the number of code points before the line's first position.
-}
type SourceText :: Type
data SourceText = SourceText (Seq Text) (Seq Int)

{- | The text of a source file's bytes, without a UTF-8 byte order mark at the start, which isn't part of the text.
Nothing when the bytes aren't UTF-8.
-}
sourceText :: ByteString -> Maybe SourceText
sourceText bytes = either (const Nothing) (Just . prepared . Seq.fromList . Text.split (== '\n')) (decodeUtf8' unmarked)
  where
    prepared :: Seq Text -> SourceText
    prepared textLines = SourceText textLines (Seq.fromList (scanl' (\before line -> before + Text.length line + 1) 0 (toList textLines)))

    unmarked :: ByteString
    unmarked = fromMaybe bytes (ByteString.stripPrefix (ByteString.pack [0xEF, 0xBB, 0xBF]) bytes)

-- | The decoded source used for GHC positions, including its original line endings.
sourceContents :: SourceText -> Text
sourceContents (SourceText textLines _) = Text.intercalate (Text.singleton '\n') (toList textLines)

{- | The text from the span's start position up to its end position, which lies one past the last character, with the line feeds between its lines.
Every code point of the text has a position, the line feed that ends a line included, and so does the end of the text.
A file that ends with a line feed thus has one more line, whose only position is the end of the text.
Nothing when the start or the end position belongs to no code point and isn't the end of the text.
A column inside a tab's expansion, a column beyond the end of its line, and a line beyond the file are such positions.
-}
spanText :: SourceText -> SourceSpan -> Maybe Text
spanText (SourceText textLines _) site = do
    (first, start, final, end) <- spanBounds textLines site
    pure $
        if spanStartLine site == spanEndLine site
            then Text.take (end - start) (Text.drop start first)
            else Text.intercalate (Text.singleton '\n') ([Text.drop start first] <> toList between <> [Text.take end final])
  where
    between :: Seq Text
    between = Seq.take (spanEndLine site - spanStartLine site - 1) (Seq.drop (spanStartLine site) textLines)

{- | The offsets of the span's start and its end in the source's text, each the number of code points that come before the position.
The text is the one that 'sourceText' keeps, which holds every line feed and no byte order mark.
The positions follow the column rule of 'spanText', so a tab and a character beyond ASCII count as they count there.
Nothing when 'spanText' gives nothing for the span.
The plugin compares these offsets with the span that GHC gave an occurrence in the buffer that it lexed.
-}
spanOffsets :: SourceText -> SourceSpan -> Maybe (Int, Int)
spanOffsets (SourceText textLines lineStarts) site = do
    (_, start, _, end) <- spanBounds textLines site
    startOffset <- Seq.lookup (spanStartLine site - 1) lineStarts
    endOffset <- Seq.lookup (spanEndLine site - 1) lineStarts
    pure (startOffset + start, endOffset + end)

-- | The one-based UTF-16 columns of both endpoints, as used by Stryker's report viewer.
spanUtf16Columns :: SourceText -> SourceSpan -> Maybe (Int, Int)
spanUtf16Columns (SourceText textLines _) site = do
    (first, start, final, end) <- spanBounds textLines site
    pure (column (Text.take start first), column (Text.take end final))
  where
    column :: Text -> Int
    column = Text.foldl' (\before ch -> before + if ch > '\xFFFF' then 2 else 1) 1

-- | The text before the span on its first line and after it on its last line.
spanContext :: SourceText -> SourceSpan -> Maybe (Text, Text)
spanContext (SourceText textLines _) site = do
    (first, start, final, end) <- spanBounds textLines site
    pure (Text.take start first, Text.drop end final)

{- | The character right after the span's end position on its line.
Nothing when the end position is the end of its line or of the text, and nothing when 'spanText' gives nothing for the span.
A carriage return right before the line feed that ends the line belongs to the end of the line, so it gives nothing as well.
Every other carriage return is a character of its line like any other.
-}
characterAfter :: SourceText -> SourceSpan -> Maybe Char
characterAfter (SourceText textLines _) site = do
    (_, _, final, end) <- spanBounds textLines site
    (character, rest) <- Text.uncons (Text.drop end final)
    if lineEnd character rest then Nothing else Just character
  where
    -- Whether the character is a carriage return before a line feed, which ends every line but the last.
    lineEnd :: Char -> Text -> Bool
    lineEnd character rest = character == '\r' && Text.null rest && spanEndLine site < Seq.length textLines

-- | Why a replacement can't take the place of the stated original at a span of a source text.
type PatchRefusal :: Type
data PatchRefusal
    = -- | A position of the span belongs to no code point and isn't the end of the text, so the span covers no text of the source, as for 'spanText'.
      SpanOutsideSource
    | -- | The span covers this text, which isn't the stated original.
      OriginalDiffers Text
    deriving stock (Eq, Show)

{- | The whole text of the source with the replacement in place of the original at the span, or the refusal.
The arguments are the source text, the span, the stated original, and the replacement.
The positions follow the column rule of 'spanText', so a tab before the span and a character beyond ASCII count as they count there.
The result holds everything before the span's start and everything after its end unchanged, with the replacement between them.
Its lines stand between the same line feeds as in the source.
A source whose bytes began with a byte order mark gives a result without it, since 'sourceText' drops the mark.
An empty span whose stated original is empty inserts the replacement at its position.
-}
patchSpan :: SourceText -> SourceSpan -> Text -> Text -> Either PatchRefusal Text
patchSpan source@(SourceText textLines _) site original replacement =
    case (spanText source site, spanBounds textLines site) of
        (Just covered, Just (first, start, final, end))
            | covered == original ->
                Right . Text.intercalate (Text.singleton '\n') $
                    toList (Seq.take (spanStartLine site - 1) textLines)
                        <> [Text.take start first <> replacement <> Text.drop end final]
                        <> toList (Seq.drop (spanEndLine site) textLines)
            | otherwise -> Left (OriginalDiffers covered)
        _ -> Left SpanOutsideSource

-- | The original and patched source line for a single-line replacement.
patchLine :: SourceText -> SourceSpan -> Text -> Text -> Maybe (Text, Text)
patchLine source@(SourceText textLines _) site original replacement = do
    (first, start, _, end) <- spanBounds textLines site
    if spanStartLine site == spanEndLine site && spanText source site == Just original
        then Just (first, Text.take start first <> replacement <> Text.drop end first)
        else Nothing

-- | The span's first line with the number of code points before the start, and its last line with the number of code points before the end.
spanBounds :: Seq Text -> SourceSpan -> Maybe (Text, Int, Text, Int)
spanBounds textLines site = do
    first <- Seq.lookup (spanStartLine site - 1) textLines
    final <- Seq.lookup (spanEndLine site - 1) textLines
    start <- offsetOfColumn first (spanStartColumn site)
    end <- offsetOfColumn final (spanEndColumn site)
    pure (first, start, final, end)

{- | The number of code points before the position at this column of a line without its line feed.
The position after the line's last code point belongs to the line feed that ends the line or to the end of the text.
-}
offsetOfColumn :: Text -> Int -> Maybe Int
offsetOfColumn line column = go 0 1 (Text.unpack line)
  where
    go :: Int -> Int -> String -> Maybe Int
    go offset current rest
        | current == column = Just offset
        | current > column = Nothing
        | otherwise = case rest of
            [] -> Nothing
            character : later -> go (offset + 1) (columnAfter current character) later

-- | The column after a code point at this column, which is the next tab stop for a tab.
columnAfter :: Int -> Char -> Int
columnAfter column character = case character of
    '\t' -> ((column - 1) `div` 8 + 1) * 8 + 1
    _ -> column + 1
