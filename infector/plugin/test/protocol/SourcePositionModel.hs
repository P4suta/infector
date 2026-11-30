{-# LANGUAGE OverloadedStrings #-}

{- | GHC's source positions, modelled on the code points of a text one at a time.
The tests of the source text check their expected spans and texts with this model, never with the code under test.
-}
module SourcePositionModel (
    Position,
    advance,
    positionAfter,
    positions,
    modelText,
    modelSpanText,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')

-- | A line and a column, both counted from 1.
type Position :: Type
type Position = (Int, Int)

{- | The position after a code point at this position.
A line feed starts the next line at column 1.
A tab moves to the next tab stop, and the tab stops lie at the columns 9, 17, 25, and onward.
Every other code point moves one column.
-}
advance :: Position -> Char -> Position
advance (line, column) character = case character of
    '\n' -> (line + 1, 1)
    '\t' -> (line, ((column - 1) `div` 8 + 1) * 8 + 1)
    _ -> (line, column + 1)

-- | The position of whatever follows a text that starts at line 1 and column 1.
positionAfter :: Text -> Position
positionAfter = Text.foldl' advance (1, 1)

-- | The position of each code point of a text that starts at line 1 and column 1, in order, followed by the end of the text.
positions :: Text -> [Position]
positions text = scanl advance (1, 1) (Text.unpack text)

-- | A file's bytes as UTF-8 text without a byte order mark at the start, or nothing when the bytes aren't UTF-8.
modelText :: ByteString -> Maybe Text
modelText bytes = either (const Nothing) Just (decodeUtf8' (fromMaybe bytes (ByteString.stripPrefix "\xEF\xBB\xBF" bytes)))

{- | The code points whose positions lie from the start up to before the end.
Nothing unless a code point of the text or the end of the text has each of the two positions.
-}
modelSpanText :: Text -> Position -> Position -> Maybe Text
modelSpanText text start end
    | start `elem` existing && end `elem` existing = Just (Text.pack [character | (position, character) <- zip existing (Text.unpack text), start <= position, position < end])
    | otherwise = Nothing
  where
    existing :: [Position]
    existing = positions text
