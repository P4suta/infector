{-# LANGUAGE OverloadedStrings #-}

-- | The JSON writer of the protocol, whose output format every file that the protocol writes as JSON shares.
module Infector.Protocol.Json (
    Json (..),
    renderJson,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.Char (ord)
import Data.Kind (Type)
import Data.List (intersperse)
import Data.Text (Text)
import Data.Text qualified as Text

-- | A JSON value whose objects keep their members in the order that the writer writes them.
type Json :: Type
data Json
    = JsonObject [(Text, Json)]
    | JsonArray [Json]
    | JsonString Text
    | JsonNumber Int

{- | The value as UTF-8 JSON.
A nonempty object or array puts each member on a line of its own, indented two spaces deeper than the line that opens it.
It closes on a line at the opening line's indentation.
An empty object is @{}@ and an empty array is @[]@.
A colon and a space separate a key from its value, a comma ends every member but the last, and the output ends with one line feed.
A string escapes the quotation mark and the backslash with a backslash.
It writes U+0008, U+0009, U+000A, U+000C, and U+000D as @\\b@, @\\t@, @\\n@, @\\f@, and @\\r@.
It writes every other character below U+0020 as @\\u00@ followed by two lowercase hexadecimal digits, and keeps all other characters as their UTF-8 bytes.
Numbers are decimal integers.
-}
renderJson :: Json -> ByteString
renderJson json = ByteString.toStrict (Builder.toLazyByteString (jsonAt 0 json <> "\n"))

-- | A value whose opening line starts at this depth of indentation.
jsonAt :: Int -> Json -> Builder
jsonAt depth json = case json of
    JsonObject members -> container '{' '}' [jsonString key <> ": " <> jsonAt (depth + 1) value | (key, value) <- members]
    JsonArray elements -> container '[' ']' (map (jsonAt (depth + 1)) elements)
    JsonString text -> jsonString text
    JsonNumber number -> Builder.intDec number
  where
    container :: Char -> Char -> [Builder] -> Builder
    container open close items
        | null items = Builder.char7 open <> Builder.char7 close
        | otherwise =
            Builder.char7 open
                <> "\n"
                <> mconcat (intersperse ",\n" (map (indentation (depth + 1) <>) items))
                <> "\n"
                <> indentation depth
                <> Builder.char7 close

indentation :: Int -> Builder
indentation depth = Builder.string7 (replicate (2 * depth) ' ')

jsonString :: Text -> Builder
jsonString text = Builder.char7 '\x22' <> foldMap escaped (Text.unpack text) <> Builder.char7 '\x22'
  where
    escaped :: Char -> Builder
    escaped character = case character of
        '\x22' -> "\\\x22"
        '\\' -> "\\\\"
        '\b' -> "\\b"
        '\t' -> "\\t"
        '\n' -> "\\n"
        '\f' -> "\\f"
        '\r' -> "\\r"
        _
            | character < '\x20' -> "\\u00" <> Builder.word8HexFixed (fromIntegral (ord character))
            | otherwise -> Builder.charUtf8 character
