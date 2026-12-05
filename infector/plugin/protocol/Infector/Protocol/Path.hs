{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The two kinds of path in the protocol, canonical absolute paths and source paths relative to the project root, and the path that leads from a root to a file.
module Infector.Protocol.Path (
    AbsolutePath,
    parseAbsolutePath,
    renderAbsolutePath,
    SourcePath,
    parseSourcePath,
    renderSourcePath,
    SourcePathRejection (..),
    relativeSourcePath,
) where

import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text

-- | A path that starts with @/@, where the command-line tool and the plugin put canonical real paths.
type AbsolutePath :: Type
newtype AbsolutePath = AbsolutePath Text
    deriving stock (Eq, Ord, Show)

-- | Accepts a text that starts with @/@.
parseAbsolutePath :: Text -> Maybe AbsolutePath
parseAbsolutePath path
    | "/" `Text.isPrefixOf` path = Just (AbsolutePath path)
    | otherwise = Nothing

-- | Return the absolute path with its original spelling.
renderAbsolutePath :: AbsolutePath -> Text
renderAbsolutePath (AbsolutePath path) = path

-- | A source file's path relative to the canonical project root, with @/@ between its directories on every platform.
type SourcePath :: Type
newtype SourcePath = SourcePath Text
    deriving stock (Eq, Ord, Show)

-- | Why a text isn't a project-relative source path.
type SourcePathRejection :: Type
data SourcePathRejection
    = EmptySourcePath
    | -- | The path starts with @/@.
      AbsoluteSourcePath
    | -- | The path contains a backslash, the separator of another platform.
      BackslashInSourcePath
    deriving stock (Eq, Show)

-- | Accepts a nonempty relative path that separates its directories with @/@ alone.
parseSourcePath :: Text -> Either SourcePathRejection SourcePath
parseSourcePath path
    | Text.null path = Left EmptySourcePath
    | "/" `Text.isPrefixOf` path = Left AbsoluteSourcePath
    | Text.elem '\\' path = Left BackslashInSourcePath
    | otherwise = Right (SourcePath path)

-- | Return the project-relative path as it appears in a manifest.
renderSourcePath :: SourcePath -> Text
renderSourcePath (SourcePath path) = path

{- | The path from a root directory to a file, both canonical, with one @..@ segment for each directory of the root that the file isn't below.
A path below the root has no @..@ segment.
A path outside the root can start with @..\/other\/src\/Foo.hs@.
Nothing in two cases, so the result is always a path that 'parseSourcePath' accepts.
The first is a file that's the root itself.
The second is a file whose path holds a backslash in a segment of the result.
A backslash in a segment that the root and the file share doesn't count.
The root comes first, and the file second.
-}
relativeSourcePath :: AbsolutePath -> AbsolutePath -> Maybe SourcePath
relativeSourcePath root file
    | null climbs && null descent = Nothing
    | any (Text.elem '\\') descent = Nothing
    | otherwise = Just (SourcePath (Text.intercalate "/" (map (const "..") climbs <> descent)))
  where
    rootSegments :: [Text]
    rootSegments = segments root

    shared :: Int
    shared = length (takeWhile id (zipWith (==) rootSegments (segments file)))

    climbs :: [Text]
    climbs = drop shared rootSegments

    descent :: [Text]
    descent = drop shared (segments file)

    segments :: AbsolutePath -> [Text]
    segments path = filter (not . Text.null) (Text.splitOn "/" (renderAbsolutePath path))
