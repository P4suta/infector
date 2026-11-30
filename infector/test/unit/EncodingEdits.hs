{-# LANGUAGE OverloadedStrings #-}

-- | Edits that derive refused variants from bytes that the manifest encoder wrote, so no test spells out a whole manifest.
module EncodingEdits (replaceOnce, swapTwoElements, dropFinalLineFeed, firstDifference) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Test.Tasty.HUnit (assertFailure)

-- | The bytes with the one occurrence of a fragment replaced, or a failed assertion when the fragment doesn't occur exactly once.
replaceOnce :: ByteString -> ByteString -> ByteString -> IO ByteString
replaceOnce fragment replacement bytes = case ByteString.breakSubstring fragment bytes of
    (before, rest)
        | ByteString.null rest -> assertFailure ("the fragment " <> show fragment <> " doesn't occur in the bytes")
        | fragment `ByteString.isInfixOf` ByteString.drop 1 rest -> assertFailure ("the fragment " <> show fragment <> " occurs more than once in the bytes")
        | otherwise -> pure (before <> replacement <> ByteString.drop (ByteString.length fragment) rest)

{- | The bytes with the two elements of the array under a top-level key swapped, in the layout that the encoder writes.
A test that applies it fails when the array doesn't hold exactly two objects.
-}
swapTwoElements :: ByteString -> ByteString -> IO ByteString
swapTwoElements key bytes = do
    (before, afterOpening) <- breakAround opening bytes
    (elements, after) <- breakAround closing afterOpening
    (firstElement, secondBody) <- breakAround separator elements
    firstBody <- maybe (assertFailure ("the array under " <> show key <> " doesn't start with an object")) pure (ByteString.stripPrefix elementStart firstElement)
    if separator `ByteString.isInfixOf` secondBody
        then assertFailure ("the array under " <> show key <> " holds more than two elements")
        else pure (before <> opening <> elementStart <> secondBody <> separator <> firstBody <> closing <> after)
  where
    opening :: ByteString
    opening = "  \"" <> key <> "\": [\n"

    elementStart :: ByteString
    elementStart = "    {\n"

    separator :: ByteString
    separator = "\n    },\n" <> elementStart

    closing :: ByteString
    closing = "\n    }\n  ]"

-- | The bytes before and after the first occurrence of a fragment, or a failed assertion when the fragment doesn't occur.
breakAround :: ByteString -> ByteString -> IO (ByteString, ByteString)
breakAround fragment bytes = case ByteString.breakSubstring fragment bytes of
    (before, rest)
        | ByteString.null rest -> assertFailure ("the fragment " <> show fragment <> " doesn't occur in the bytes")
        | otherwise -> pure (before, ByteString.drop (ByteString.length fragment) rest)

-- | The bytes without their final line feed, or a failed assertion when they don't end with one.
dropFinalLineFeed :: ByteString -> IO ByteString
dropFinalLineFeed bytes = maybe (assertFailure "the bytes don't end with a line feed") pure (ByteString.stripSuffix "\n" bytes)

-- | The zero-based offset of the first byte where two byte strings differ, or the length of the shorter one when it's a prefix of the other.
firstDifference :: ByteString -> ByteString -> Int
firstDifference left right = length (takeWhile id (ByteString.zipWith (==) left right))
