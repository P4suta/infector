{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The session file, through which the command-line tool passes the project root and the mutable source files to the plugin.
The file is UTF-8 text, so the plugin reads it with boot packages alone.
Its first line is exactly @infector-session 1@, and its second line is the absolute canonical project root.
Each further line is the absolute canonical path of one mutable source file.
Those paths ascend in byte order, and no path appears twice.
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

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (find, for_)
import Data.Kind (Type)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Infector.Protocol.Digest (Digest, digestOf, renderDigest)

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

-- | Why bytes aren't a session file, with line numbers that count from 1.
type SessionDecodeFailure :: Type
data SessionDecodeFailure
    = EmptySessionFile
    | -- | The bytes aren't UTF-8.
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
    | {- | The path on the line with this number comes before the path of the mutable file on the previous line in byte order.
      The root line takes no part in this comparison.
      -}
      UnsortedEntry Int
    | {- | The path on the line with this number repeats the path of the mutable file on the previous line.
      The root line takes no part in this comparison.
      -}
      DuplicateEntry Int
    deriving stock (Eq, Show)

-- | Reads exactly the bytes that 'encodeSession' writes.
decodeSession :: ByteString -> Either SessionDecodeFailure Session
decodeSession bytes
    | ByteString.null bytes = Left EmptySessionFile
    | otherwise = do
        text <- first (const InvalidUtf8) (decodeUtf8' bytes)
        unless ("\n" `Text.isSuffixOf` text) (Left MissingFinalLineFeed)
        afterHeader <- maybe (Left WrongHeader) Right (Text.stripPrefix (sessionHeader <> "\n") text)
        case Text.lines afterHeader of
            [] -> Left MissingRoot
            rootLine : fileLines -> Session <$> pathOnLine 2 rootLine <*> (Set.fromList <$> mutableFiles 3 Nothing fileLines)

-- | The path on the line with this number.
pathOnLine :: Int -> Text -> Either SessionDecodeFailure AbsolutePath
pathOnLine number line = case parseAbsolutePath line of
    Nothing -> Left (RelativePath number)
    Just path
        | Text.elem '\r' line -> Left (CarriageReturnInLine number)
        | otherwise -> Right path

-- | The paths of the lines of mutable files, the first of which has this number and follows the given path.
mutableFiles :: Int -> Maybe AbsolutePath -> [Text] -> Either SessionDecodeFailure [AbsolutePath]
mutableFiles _ _ [] = Right []
mutableFiles number previous (line : rest) = do
    path <- pathOnLine number line
    for_ previous $ \before -> case compare path before of
        LT -> Left (UnsortedEntry number)
        EQ -> Left (DuplicateEntry number)
        GT -> Right ()
    (path :) <$> mutableFiles (number + 1) (Just path) rest

-- | The first eight bytes of the MD5 digest of a session file's exact bytes.
type SessionDigest :: Type
newtype SessionDigest = SessionDigest Digest
    deriving stock (Eq, Show)

sessionDigest :: ByteString -> SessionDigest
sessionDigest bytes = SessionDigest (digestOf bytes)

-- | The digest as 16 lowercase hexadecimal digits.
renderSessionDigest :: SessionDigest -> Text
renderSessionDigest (SessionDigest digest) = renderDigest digest

-- | The name of the file that holds the session with this digest, @session-<digest>.txt@.
sessionFileName :: SessionDigest -> FilePath
sessionFileName digest = "session-" <> Text.unpack (renderSessionDigest digest) <> ".txt"

-- | Whether a canonical path is one of the session's mutable source files.
isMutable :: Session -> AbsolutePath -> Bool
isMutable session path = Set.member path (sessionMutableFiles session)
