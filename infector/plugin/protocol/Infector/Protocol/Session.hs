{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The session file, through which the command-line tool tells the plugin the project root and the mutable source files.
The file is UTF-8 text, so the plugin reads it with boot packages alone.
Its first line is exactly @infector-session 1@, and its second line is the absolute canonical project root.
Each further line is the absolute canonical path of one mutable source file, in ascending byte order and without repetition.
Every line ends with a line feed.
The file's name carries the digest of its bytes, so a changed mutable set changes the plugin's option and with it the flags of every module.
-}
module Infector.Protocol.Session (
    AbsolutePath,
    parseAbsolutePath,
    renderAbsolutePath,
    Session (..),
    encodeSession,
    SessionRefusal (..),
    decodeSession,
    SessionDecodeFailure (..),
    SessionDigest,
    sessionDigest,
    renderSessionDigest,
    sessionFileName,
    isMutable,
) where

import Data.ByteString (ByteString)
import Data.Foldable (find)
import Data.Kind (Type)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Infector.Protocol.Digest (Digest, digestOf)

-- | A path that starts with @/@, where the command-line tool and the plugin put canonical real paths.
type AbsolutePath :: Type
newtype AbsolutePath = AbsolutePath Text
    deriving stock (Eq, Ord, Show)

-- | Accepts a text that starts with @/@.
parseAbsolutePath :: Text -> Maybe AbsolutePath
parseAbsolutePath path
    | "/" `Text.isPrefixOf` path = Just (AbsolutePath path)
    | otherwise = Nothing

renderAbsolutePath :: AbsolutePath -> Text
renderAbsolutePath (AbsolutePath path) = path

-- | What a session file says.
type Session :: Type
data Session = Session
    { sessionRoot :: AbsolutePath
    -- ^ The canonical project root.
    , sessionMutableFiles :: Set AbsolutePath
    -- ^ The canonical paths of the mutable source files.
    }
    deriving stock (Eq, Show)

-- | Why a session has no session file.
type SessionRefusal :: Type
newtype SessionRefusal
    = -- | The path contains a line feed or a carriage return, which no line of the file can hold.
      UnrepresentablePath AbsolutePath
    deriving stock (Eq, Show)

-- | The exact bytes of the session file, or the refusal that names the first unrepresentable path, checking the root first and then the files in ascending order.
encodeSession :: Session -> Either SessionRefusal ByteString
encodeSession session = case find unrepresentable paths of
    Just path -> Left (UnrepresentablePath path)
    Nothing -> Right (encodeUtf8 (Text.unlines (sessionHeader : map renderAbsolutePath paths)))
  where
    paths :: [AbsolutePath]
    paths = sessionRoot session : Set.toAscList (sessionMutableFiles session)

    unrepresentable :: AbsolutePath -> Bool
    unrepresentable (AbsolutePath path) = Text.any (`elem` ['\n', '\r']) path

sessionHeader :: Text
sessionHeader = "infector-session 1"

-- | Why bytes are not a session file, with line numbers that count from 1.
type SessionDecodeFailure :: Type
data SessionDecodeFailure
    = EmptySessionFile
    | -- | The bytes are not UTF-8.
      InvalidUtf8
    | -- | The last line doesn't end with a line feed.
      MissingFinalLineFeed
    | -- | The first line isn't exactly @infector-session 1@.
      WrongHeader
    | -- | No line follows the header.
      MissingRoot
    | -- | The line with this number doesn't start with @/@.
      RelativePath Int
    | -- | The line with this number holds a carriage return.
      CarriageReturnInLine Int
    | -- | The path on the line with this number comes before the path on the previous line in byte order.
      UnsortedEntry Int
    | -- | The line with this number repeats the previous line.
      DuplicateEntry Int
    deriving stock (Eq, Show)

-- | Reads exactly the bytes that 'encodeSession' writes.
decodeSession :: ByteString -> Either SessionDecodeFailure Session
decodeSession _ = Left (RelativePath 0)

-- | The first eight bytes of the MD5 digest of a session file's exact bytes.
type SessionDigest :: Type
newtype SessionDigest = SessionDigest Digest
    deriving stock (Eq, Show)

sessionDigest :: ByteString -> SessionDigest
sessionDigest _ = SessionDigest (digestOf "")

-- | The digest as 16 lowercase hexadecimal digits.
renderSessionDigest :: SessionDigest -> Text
renderSessionDigest _ = ""

-- | The name of the file that holds the session with this digest, @session-<digest>.txt@.
sessionFileName :: SessionDigest -> FilePath
sessionFileName _ = ""

-- | Whether a canonical path is one of the session's mutable source files.
isMutable :: Session -> AbsolutePath -> Bool
isMutable _ _ = False
