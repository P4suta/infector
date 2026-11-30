{-# LANGUAGE OverloadedStrings #-}

-- | The source path from a canonical root to a canonical file, which climbs with @..@ segments out of the root.
module RelativeSourcePathTests (relativeSourcePathTests) where

import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.MutantIdentity (relativeSourcePath, renderSourcePath)
import Infector.Protocol.Session (AbsolutePath, parseAbsolutePath)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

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
        ]

-- | The rendered path that the function gives for a root and a file, both written by hand.
gives :: String -> Text -> Text -> Maybe Text -> TestTree
gives description rootText fileText expected =
    testCase ("gives " <> description <> " " <> maybe "no path" (\path -> "the path " <> Text.unpack path) expected) $ do
        root <- absolute rootText
        file <- absolute fileText
        (renderSourcePath <$> relativeSourcePath root file) @?= expected

absolute :: Text -> IO AbsolutePath
absolute path = maybe (assertFailure ("a test path isn't absolute: " <> show path)) pure (parseAbsolutePath path)
