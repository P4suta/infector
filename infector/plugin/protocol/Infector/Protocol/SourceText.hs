{- | A source file's text and the text that a source span covers in it, by the positions that GHC reports.
Lines and columns start at 1, and only a line feed starts a line.
Each code point advances the column by one, also outside the Basic Multilingual Plane.
A carriage return, a form feed, and a vertical tab each count as one column.
A tab moves to the next tab stop, and the tab stops lie 8 columns apart, at the columns 9, 17, 25, and onward.
-}
module Infector.Protocol.SourceText (
    SourceText,
    sourceText,
    spanText,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Infector.Protocol.MutantIdentity (SourceSpan, spanEndColumn, spanEndLine, spanStartColumn, spanStartLine)

-- | A source file's text, prepared for lookups by line, so that finding the text of a span never scans the whole file.
type SourceText :: Type
newtype SourceText = SourceText (Seq Text)

{- | The text of a source file's bytes, without a UTF-8 byte order mark at the start, which isn't part of the text.
Nothing when the bytes aren't UTF-8.
-}
sourceText :: ByteString -> Maybe SourceText
sourceText bytes = either (const Nothing) (Just . SourceText . Seq.fromList . Text.split (== '\n')) (decodeUtf8' unmarked)
  where
    unmarked :: ByteString
    unmarked = fromMaybe bytes (ByteString.stripPrefix (ByteString.pack [0xEF, 0xBB, 0xBF]) bytes)

{- | The text from the span's start position up to its end position, which lies one past the last character, with the line feeds between its lines.
Every code point of the text has a position, the line feed that ends a line included, and so does the end of the text.
A file that ends with a line feed thus has one more line, whose only position is the end of the text.
Nothing when the start or the end position belongs to no code point and isn't the end of the text.
A column inside a tab's expansion, a column beyond the end of its line, and a line beyond the file are such positions.
-}
spanText :: SourceText -> SourceSpan -> Maybe Text
spanText (SourceText textLines) site = do
    first <- Seq.lookup (spanStartLine site - 1) textLines
    final <- Seq.lookup (spanEndLine site - 1) textLines
    start <- offsetOfColumn first (spanStartColumn site)
    end <- offsetOfColumn final (spanEndColumn site)
    pure $
        if spanStartLine site == spanEndLine site
            then Text.take (end - start) (Text.drop start first)
            else Text.intercalate (Text.singleton '\n') ([Text.drop start first] <> toList between <> [Text.take end final])
  where
    between :: Seq Text
    between = Seq.take (spanEndLine site - spanStartLine site - 1) (Seq.drop (spanStartLine site) textLines)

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
