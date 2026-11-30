{-# LANGUAGE OverloadedStrings #-}

-- | The source path from a canonical root to a canonical file, which climbs with @..@ segments out of the root.
module RelativeSourcePathTests (relativeSourcePathTests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Hedgehog (Gen, Property, PropertyT, Range, evalMaybe, forAll, property, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.MutantIdentity (SourcePath, relativeSourcePath, renderSourcePath)
import Infector.Protocol.Session (AbsolutePath, parseAbsolutePath)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

relativeSourcePathTests :: TestTree
relativeSourcePathTests =
    testGroup
        "relativeSourcePath"
        [ gives "a file directly in the root" "/work/layout" "/work/layout/Setup.hs" (Just "Setup.hs")
        , gives "a file in a subdirectory of the root" "/work/layout" "/work/layout/src/Layout/Grid.hs" (Just "src/Layout/Grid.hs")
        , gives "a file in a sibling directory of the root" "/work/layout" "/work/other/src/Foo.hs" (Just "../other/src/Foo.hs")
        , gives "a file two levels up" "/work/projects/layout" "/work/Foo.hs" (Just "../../Foo.hs")
        , gives "a file below the root directory" "/" "/work/layout/Foo.hs" (Just "work/layout/Foo.hs")
        , gives "a file whose segments lie outside ASCII" "/work/Größe" "/work/Ébauche/src/Ünder.hs" (Just "../Ébauche/src/Ünder.hs")
        , gives "a file in a sibling whose name starts with the root's name, which isn't below the root" "/work/layout" "/work/layout-extra/Foo.hs" (Just "../layout-extra/Foo.hs")
        , gives "the root itself" "/work/layout" "/work/layout" Nothing
        , testCase "gives no path when a segment of the result holds a backslash, but ignores one in a segment that both share" $ do
            shared <- pathFrom "/work/la\\yout" "/work/la\\yout/src/A.hs"
            shared @?= Just "src/A.hs"
            below <- pathFrom "/work/layout" "/work/layout/src/Odd\\Name.hs"
            below @?= Nothing
            beside <- pathFrom "/work/layout" "/work/ot\\her/Foo.hs"
            beside @?= Nothing
        , testProperty "gives a path that leads from the root to the file when .. climbs one directory" resolvesToFile
        , testProperty "gives a file below the root its segments below the root and no .. segment" keepsSegmentsBelowRoot
        , testProperty "never gives a path that starts with /" neverStartsWithSlash
        ]

resolvesToFile :: Property
resolvesToFile = property $ do
    (rootSegments, fileSegments) <- forAll genDistinctPair
    path <- evalMaybe =<< relativeOf rootSegments fileSegments
    resolve rootSegments (Text.splitOn "/" (renderSourcePath path)) === fileSegments

keepsSegmentsBelowRoot :: Property
keepsSegmentsBelowRoot = property $ do
    rootSegments <- forAll (genSegments (Range.linear 0 4))
    below <- forAll (genSegments (Range.linear 1 4))
    path <- relativeOf rootSegments (rootSegments <> below)
    (renderSourcePath <$> path) === Just (Text.intercalate "/" below)

neverStartsWithSlash :: Property
neverStartsWithSlash = property $ do
    (rootSegments, fileSegments) <- forAll genDistinctPair
    path <- evalMaybe =<< relativeOf rootSegments fileSegments
    Text.take 1 (renderSourcePath path) /== "/"

-- | The function's result for a root and a file given by their segments.
relativeOf :: [Text] -> [Text] -> PropertyT IO (Maybe SourcePath)
relativeOf rootSegments fileSegments = do
    root <- evalMaybe (parseAbsolutePath (rendered rootSegments))
    file <- evalMaybe (parseAbsolutePath (rendered fileSegments))
    pure (relativeSourcePath root file)
  where
    rendered :: [Text] -> Text
    rendered segments = "/" <> Text.intercalate "/" segments

-- | The segments of a directory after following a relative path's segments from it, where @..@ leaves the last directory.
resolve :: [Text] -> [Text] -> [Text]
resolve directory segments = case segments of
    [] -> directory
    ".." : rest -> resolve (take (length directory - 1) directory) rest
    segment : rest -> resolve (directory <> [segment]) rest

{- | The segments of a root and of a different file, which share a generated prefix.
Either may lie below the other, or both may branch apart after the prefix.
-}
genDistinctPair :: Gen ([Text], [Text])
genDistinctPair = do
    shared <- genSegments (Range.linear 0 3)
    rootRest <- genSegments (Range.linear 0 3)
    fileRest <- Gen.filter (/= rootRest) (genSegments (Range.linear 0 3))
    pure (shared <> rootRest, shared <> fileRest)

genSegments :: Range Int -> Gen [Text]
genSegments range = Gen.list range genSegment

-- | A segment of a canonical path, which is never empty, never @.@ or @..@, and never holds @/@, drawn mostly from names that are prefixes of one another.
genSegment :: Gen Text
genSegment =
    Gen.frequency
        [ (3, Gen.element ["work", "layout", "layout-extra", "src", "a", "Größe", "é"])
        , (1, Gen.filter (`notElem` [".", ".."]) (Gen.text (Range.linear 1 8) (Gen.frequency [(8, Gen.alphaNum), (1, Gen.element ['.', '-', ' ', 'É', '\x1F600'])])))
        ]

-- | The rendered path that the function gives for a root and a file, both written by hand.
gives :: String -> Text -> Text -> Maybe Text -> TestTree
gives description rootText fileText expected =
    testCase ("gives " <> description <> " " <> maybe "no path" (\path -> "the path " <> Text.unpack path) expected) $
        pathFrom rootText fileText >>= (@?= expected)

-- | The rendered path that the function gives for a root and a file.
pathFrom :: Text -> Text -> IO (Maybe Text)
pathFrom rootText fileText = do
    root <- absolute rootText
    file <- absolute fileText
    pure (renderSourcePath <$> relativeSourcePath root file)

absolute :: Text -> IO AbsolutePath
absolute path = maybe (assertFailure ("a test path isn't absolute: " <> show path)) pure (parseAbsolutePath path)
