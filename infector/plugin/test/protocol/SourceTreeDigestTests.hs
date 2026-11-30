{-# LANGUAGE OverloadedStrings #-}

{- | The digest of a source tree against digests that the system @md5@ tool computed over netstrings written by hand.
Each golden digest is the first 16 hexadecimal digits that @/usr/bin/printf '<netstrings>' | md5@ printed, with octal escapes for the bytes outside ASCII text.
-}
module SourceTreeDigestTests (sourceTreeDigestTests) where

import Data.ByteString (ByteString)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Hedgehog (Gen, Property, forAll, property, (/==), (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Protocol.Digest (digestOf, renderDigest)
import Infector.Protocol.SourceTree (sourceTreeDigest)
import SourceTreeModel (sourceTreeInput)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

sourceTreeDigestTests :: TestTree
sourceTreeDigestTests =
    testGroup
        "sourceTreeDigest"
        [ golden "an empty tree" Map.empty "" "d41d8cd98f00b204"
        , golden
            "one package description"
            (Map.singleton "infector-plugin.cabal" "name: infector-plugin\n")
            "21:infector-plugin.cabal,22:name: infector-plugin\n,"
            "bfd3b4092f80f124"
        , golden
            "three files in byte order of their paths, one with a path outside ASCII, one empty, and one whose bytes aren't UTF-8"
            (Map.fromList [("src/Éclat.hs", "\xFF\NUL:,\x80"), ("src/alpha.hs", "module Alpha where\n"), ("src/Zeta.hs", "")])
            ("11:src/Zeta.hs,0:,12:src/alpha.hs,19:module Alpha where\n,13:" <> encodeUtf8 "src/Éclat.hs" <> ",5:\xFF\NUL:,\x80,")
            "8344ab3507211bf2"
        , testCase "frames each path and content, so moving a byte from the path to the content changes the digest" $ do
            let digest = sourceTreeDigest (Map.singleton "ab" "c")
            assertBool ("both trees have the digest " <> show digest) (digest /= sourceTreeDigest (Map.singleton "a" "bc"))
        , testProperty "equals the digest of the netstrings of every path and content in ascending path order" agreesWithModel
        , testProperty "changes when one path changes" changedPathChangesDigest
        , testProperty "changes when the bytes of one file change" changedContentChangesDigest
        ]

{- | A tree whose netstrings, written by hand, md5 digested as the given digest.
The case checks the tests' own model against those netstrings before it checks the function.
-}
golden :: String -> Map Text ByteString -> ByteString -> Text -> TestTree
golden description files netstrings expected =
    testCase ("gives " <> description <> " the digest that md5 computed") $ do
        sourceTreeInput files @?= netstrings
        renderDigest (sourceTreeDigest files) @?= expected

agreesWithModel :: Property
agreesWithModel = property $ do
    files <- forAll genTree
    sourceTreeDigest files === digestOf (sourceTreeInput files)

changedPathChangesDigest :: Property
changedPathChangesDigest = property $ do
    files <- forAll genNonEmptyTree
    (old, content) <- forAll (Gen.element (Map.toList files))
    new <- forAll (Gen.filter (`Map.notMember` files) genPath)
    sourceTreeDigest (Map.insert new content (Map.delete old files)) /== sourceTreeDigest files

changedContentChangesDigest :: Property
changedContentChangesDigest = property $ do
    files <- forAll genNonEmptyTree
    (path, old) <- forAll (Gen.element (Map.toList files))
    new <- forAll (Gen.filter (/= old) genContent)
    sourceTreeDigest (Map.insert path new files) /== sourceTreeDigest files

genTree :: Gen (Map Text ByteString)
genTree = Gen.map (Range.linear 0 6) genFile

genNonEmptyTree :: Gen (Map Text ByteString)
genNonEmptyTree = Gen.map (Range.linear 1 6) genFile

genFile :: Gen (Text, ByteString)
genFile = (,) <$> genPath <*> genContent

-- | A relative path with @/@ separators that mixes ASCII letters with characters that sort after them.
genPath :: Gen Text
genPath = Gen.text (Range.linear 1 24) (Gen.frequency [(8, Gen.alphaNum), (2, Gen.element ['/', '.', '-', '_']), (1, Gen.element ['É', 'ü', '\x1F600'])])

genContent :: Gen ByteString
genContent = Gen.bytes (Range.linear 0 48)
