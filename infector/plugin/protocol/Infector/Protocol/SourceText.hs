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
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.MutantIdentity (SourceSpan)

-- | A source file's text, prepared for lookups by line, so that finding the text of a span never scans the whole file.
type SourceText :: Type
data SourceText = SourceText

{- | The text of a source file's bytes, without a UTF-8 byte order mark at the start, which isn't part of the text.
Nothing when the bytes aren't UTF-8.
-}
sourceText :: ByteString -> Maybe SourceText
sourceText _ = Just SourceText

{- | The text from the span's start position up to its end position, which lies one past the last character, with the line feeds between its lines.
Every code point of the text has a position, the line feed that ends a line included, and so does the end of the text.
A file that ends with a line feed thus has one more line, whose only position is the end of the text.
Nothing when the start or the end position belongs to no code point and isn't the end of the text.
A column inside a tab's expansion, a column beyond the end of its line, and a line beyond the file are such positions.
-}
spanText :: SourceText -> SourceSpan -> Maybe Text
spanText _ _ = Just (Text.singleton '\xFFFF')
