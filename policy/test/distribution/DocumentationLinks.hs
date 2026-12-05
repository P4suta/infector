{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Follow references in the files Cabal puts in a documentation archive or local reference.
module DocumentationLinks (Location (..), brokenLinks, undocumentedDeclarations) where

import Control.Monad (forM)
import Data.Aeson (Value, eitherDecodeFileStrict, withObject, (.:))
import Data.Aeson.Types (parseEither)
import Data.ByteString qualified as Bytes
import Data.Kind (Type)
import Data.List (intercalate, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8)
import Distribution.ModuleName (components)
import Distribution.PackageDescription (LibraryName (LSubLibName), exposedModules, libName, library, subLibraries, unUnqualComponentName)
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescription, runParseResult)
import Network.URI (parseURI, parseURIReference, relativeTo, unEscapeString, uriAuthority, uriFragment, uriPath, uriScheme)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath.Posix (takeDirectory, takeExtension, takeFileName, (</>))
import Text.HTML.TagSoup (Tag (TagOpen), parseTags)
import Text.HTML.TagSoup.Tree (TagTree (TagBranch), parseTree, universeTree)

undocumentedDeclarations :: Location -> FilePath -> FilePath -> IO [String]
undocumentedDeclarations location description root = do
    bytes <- Bytes.readFile description
    package <- either (fail . show) pure (snd (runParseResult (parseGenericPackageDescription bytes)))
    let manifest = flattenPackageDescription package
    public <- maybe (fail ("missing public library in " <> description)) pure (library manifest)
    let sublibraries = [(unUnqualComponentName name, lib) | location == Local, lib <- subLibraries manifest, LSubLibName name <- [libName lib]]
        pages = [directory </> intercalate "-" (components mdl) <> ".html" | (directory, lib) <- ("", public) : sublibraries, mdl <- exposedModules lib]
    concat <$> traverse checkPage pages
  where
    checkPage file = do
        let path = root </> file
        present <- doesFileExist path
        if present then undocumented file . parseTree . decodeUtf8 <$> Bytes.readFile path else pure [file]
    undocumented file trees =
        [ file <> "#" <> Text.unpack name
        | TagBranch "div" top children <- universeTree trees
        , lookup "class" top == Just "top"
        , null [() | TagBranch "div" attrs (_ : _) <- children, lookup "class" attrs == Just "doc"]
        , TagBranch "p" header signature <- children
        , lookup "class" header == Just "src"
        , TagBranch "a" attrs _ <- signature
        , Just name <- [lookup "id" attrs]
        ]

type Location :: Type
data Location = Hackage | Local
    deriving stock (Eq)

type Target :: Type
data Target = Member FilePath Text | Installed FilePath Text | External | Invalid

brokenLinks :: Location -> FilePath -> String -> IO [String]
brokenLinks location root package = do
    files <- descend root ""
    pages <- forM (filter ((== ".html") . takeExtension) files) $ \path -> do
        tags <- htmlTags (root </> path)
        pure (path, (anchors tags, links tags))
    styles <- forM (filter ((== ".css") . takeExtension) files) $ \path -> do
        contents <- decodeUtf8 <$> Bytes.readFile (root </> path)
        let asset = Text.dropAround (`elem` ("'\"" :: String)) . Text.strip . Text.takeWhile (/= ')')
        pure (path, map asset (drop 1 (Text.splitOn "url(" contents)))
    jumps <- concat <$> traverse (jumpLinks root) (filter ((== "doc-index.json") . takeFileName) files)
    let refs = [(page, url, resolve package page url) | (page, urls) <- [(p, refs') | (p, (_, refs')) <- pages] <> styles <> jumps, url <- urls]
        members = Set.fromList files
        pageIds = Map.fromList [(path, ids) | (path, (ids, _)) <- pages]
        installed = Map.fromListWith (<>) [(file, Set.singleton anchor) | location == Local, (_, _, Installed file anchor) <- refs]
    externalFiles <- Map.traverseWithKey installedAnchors installed
    let valid (Member path fragment) = Set.member path members && (Text.null fragment || maybe False (Set.member fragment) (Map.lookup path pageIds))
        valid (Installed path fragment) = maybe False (Set.member fragment) (Map.lookup path externalFiles)
        valid External = True
        valid Invalid = False
    pure [page <> " -> " <> Text.unpack url | (page, url, target) <- refs, not (valid target)]

resolve :: String -> FilePath -> Text -> Target
resolve package page link =
    case (parseURI ("https://hackage.haskell.org" <> prefix <> page), parseURIReference (Text.unpack link)) of
        (Just base, Just relative) ->
            let destination = relativeTo relative base
                path = uriPath destination
                fragment = Text.pack (unEscapeString (drop 1 (uriFragment destination)))
             in if uriScheme destination == "file:"
                    then Installed (unEscapeString path) fragment
                    else case Text.stripPrefix (Text.pack prefix) (Text.pack path) of
                        Just target | uriAuthority destination == uriAuthority base -> Member (unEscapeString (Text.unpack target)) fragment
                        _
                            | uriAuthority destination == uriAuthority base && ("/package/" <> package <> "/") `isPrefixOf` path -> Invalid
                            | not (null (uriScheme relative)) || isJust (uriAuthority relative) -> External
                            | path == "/package/" <> package || Text.isPrefixOf "/package/" link -> External
                            | otherwise -> Invalid
        _ -> Invalid
  where
    prefix = "/package/" <> package <> "/docs/"

installedAnchors :: FilePath -> Set.Set Text -> IO (Set.Set Text)
installedAnchors file wanted = do
    exists <- doesFileExist file
    if not exists
        then pure Set.empty
        else
            if Set.null (Set.delete "" wanted)
                then pure (Set.singleton "")
                else Set.insert "" . anchors <$> htmlTags file

htmlTags :: FilePath -> IO [Tag Text]
htmlTags path = parseTags . decodeUtf8 <$> Bytes.readFile path

anchors :: [Tag Text] -> Set.Set Text
anchors tags = Set.fromList [value | TagOpen element attrs <- tags, (key, value) <- attrs, key == "id" || (element == "a" && key == "name")]

links :: [Tag Text] -> [Text]
links tags = [url | TagOpen _ attrs <- tags, (key, url) <- attrs, key == "href" || key == "src"]

jumpLinks :: FilePath -> FilePath -> IO [(FilePath, [Text])]
jumpLinks root file = do
    entries <- (eitherDecodeFileStrict (root </> file) :: IO (Either String [Value])) >>= either fail pure
    either fail (pure . concat) (traverse (parseEither entryLinks) entries)
  where
    entryLinks = withObject "Quick Jump entry" $ \entry -> do
        link <- entry .: "link"
        markup <- entry .: "display_html"
        let page = takeDirectory file </> Text.unpack (Text.takeWhile (/= '#') link)
        pure [(file, [link]), (page, links (parseTags markup))]

descend :: FilePath -> FilePath -> IO [FilePath]
descend root relative = do
    names <- listDirectory (root </> relative)
    concat <$> traverse visit names
  where
    visit name = do
        let path = relative </> name
        directory <- doesDirectoryExist (root </> path)
        if directory then descend root path else pure [path]
