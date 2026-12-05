{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The session file, through which the command-line tool passes the project root and the mutable source files to the plugin.
The file is UTF-8 text, so the plugin reads it with boot packages alone.
Its first line is exactly @infector-session 1@, and its second line is the absolute canonical project root.
Each further line is the absolute canonical path of one mutable source file.
Those paths ascend in byte order, and no path appears twice.
Every line ends with a line feed.
The file's name carries the digest of its bytes, so a changed mutable set changes the plugin's option and with it the flags of every module.
Each mutable file has a source path from the root, and every path excludes line breaks.
-}
module Infector.Protocol.Session (
    AbsolutePath,
    parseAbsolutePath,
    renderAbsolutePath,
    Session,
    session,
    SessionRejection (..),
    sessionRoot,
    sessionMutableFiles,
    encodeSession,
    decodeSession,
    SessionDecodeFailure (..),
    SessionDigest,
    sessionDigest,
    renderSessionDigest,
    parseSessionDigest,
    sessionFileName,
    requireModuleOption,
    mutableSourcePath,
) where

import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (for_)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Infector.Protocol.Digest (Digest, DigestRejection, digestOf, parseDigest, renderDigest)
import Infector.Protocol.Path (AbsolutePath, SourcePath, parseAbsolutePath, relativeSourcePath, renderAbsolutePath)

-- | What a session file says: the canonical project root, and the canonical path of each mutable source file with its source path from that root.
type Session :: Type
data Session = Session AbsolutePath (Map AbsolutePath SourcePath)
    deriving stock (Eq, Show)

-- | Ask an external GHC plugin to honor the module's effective session option.
requireModuleOption :: String
requireModuleOption = "--require-module-option"

{- | The session with this root and these mutable files, or the rejection that names the first offending path.
It checks the root first and then the files in ascending order.
When one file both holds a line break and has no source path from the root, 'UnrepresentablePath' names it.
-}
session :: AbsolutePath -> Set AbsolutePath -> Either SessionRejection Session
session root files = do
    representable root
    Session root <$> Map.traverseWithKey checked (Map.fromSet (relativeSourcePath root) files)
  where
    checked :: AbsolutePath -> Maybe SourcePath -> Either SessionRejection SourcePath
    checked file path = representable file *> maybe (Left (FileWithoutSourcePath file)) Right path

    representable :: AbsolutePath -> Either SessionRejection ()
    representable path = when (Text.any (`elem` ['\n', '\r']) (renderAbsolutePath path)) (Left (UnrepresentablePath path))

-- | Why a root and mutable files make no session.
type SessionRejection :: Type
data SessionRejection
    = -- | The root or a mutable file holds a line feed or a carriage return, which no line of the session file can hold.
      UnrepresentablePath AbsolutePath
    | -- | No source path leads from the root to this mutable file, because it's the root itself or its path from the root holds a backslash in a segment.
      FileWithoutSourcePath AbsolutePath
    deriving stock (Eq, Show)

-- | The canonical project root.
sessionRoot :: Session -> AbsolutePath
sessionRoot (Session root _) = root

-- | The canonical paths of the mutable source files.
sessionMutableFiles :: Session -> Set AbsolutePath
sessionMutableFiles (Session _ files) = Map.keysSet files

-- | The exact bytes of the session file.
encodeSession :: Session -> ByteString
encodeSession (Session root files) = encodeUtf8 (Text.unlines (sessionHeader : map renderAbsolutePath (root : Map.keys files)))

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
    | -- | No source path leads from the root to the mutable file on the line with this number, as 'FileWithoutSourcePath' describes.
      MutableFileWithoutSourcePath Int
    deriving stock (Eq, Show)

{- | Reads exactly the bytes that 'encodeSession' writes.
It refuses what the constructor 'session' refuses, so a decoded session holds no mutable file without a source path from the root.
-}
decodeSession :: ByteString -> Either SessionDecodeFailure Session
decodeSession bytes
    | ByteString.null bytes = Left EmptySessionFile
    | otherwise = do
        text <- first (const InvalidUtf8) (decodeUtf8' bytes)
        unless ("\n" `Text.isSuffixOf` text) (Left MissingFinalLineFeed)
        afterHeader <- maybe (Left WrongHeader) Right (Text.stripPrefix (sessionHeader <> "\n") text)
        case Text.lines afterHeader of
            [] -> Left MissingRoot
            rootLine : fileLines -> do
                root <- pathOnLine 2 rootLine
                Session root . Map.fromList <$> mutableFiles root 3 Nothing fileLines

-- | The path on the line with this number.
pathOnLine :: Int -> Text -> Either SessionDecodeFailure AbsolutePath
pathOnLine number line = case parseAbsolutePath line of
    Nothing -> Left (RelativePath number)
    Just path
        | Text.elem '\r' line -> Left (CarriageReturnInLine number)
        | otherwise -> Right path

-- | The paths of the lines of mutable files with their source paths from this root, the first of which has this number and follows the given path.
mutableFiles :: AbsolutePath -> Int -> Maybe AbsolutePath -> [Text] -> Either SessionDecodeFailure [(AbsolutePath, SourcePath)]
mutableFiles _ _ _ [] = Right []
mutableFiles root number previous (line : rest) = do
    path <- pathOnLine number line
    for_ previous $ \before -> case compare path before of
        LT -> Left (UnsortedEntry number)
        EQ -> Left (DuplicateEntry number)
        GT -> Right ()
    sourcePath <- maybe (Left (MutableFileWithoutSourcePath number)) Right (relativeSourcePath root path)
    ((path, sourcePath) :) <$> mutableFiles root (number + 1) (Just path) rest

-- | The first eight bytes of the MD5 digest of a session file's exact bytes.
type SessionDigest :: Type
newtype SessionDigest = SessionDigest Digest
    deriving stock (Eq, Show)

-- | Hash the exact session file bytes, including its line endings.
sessionDigest :: ByteString -> SessionDigest
sessionDigest bytes = SessionDigest (digestOf bytes)

-- | The digest as 16 lowercase hexadecimal digits.
renderSessionDigest :: SessionDigest -> Text
renderSessionDigest (SessionDigest digest) = renderDigest digest

{- | Reads a session digest from exactly 16 lowercase hexadecimal digits, the inverse of 'renderSessionDigest'.
It refuses every other text with the rejection that @parseDigest@ gives for that text.
-}
parseSessionDigest :: Text -> Either DigestRejection SessionDigest
parseSessionDigest text = SessionDigest <$> parseDigest text

-- | File name for a session digest, for example @session-0123456789abcdef.txt@.
sessionFileName :: SessionDigest -> FilePath
sessionFileName digest = "session-" <> Text.unpack (renderSessionDigest digest) <> ".txt"

{- | The path from the session root to a canonical path that's one of the session's mutable source files, and nothing for any other path.
Every mutable file has such a path, so one lookup answers both whether a module is mutable and how its manifest names the file.
-}
mutableSourcePath :: Session -> AbsolutePath -> Maybe SourcePath
mutableSourcePath (Session _ files) path = Map.lookup path files
