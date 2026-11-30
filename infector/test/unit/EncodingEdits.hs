-- | Edits that derive refused variants from bytes that the manifest encoder wrote, so no test spells out a whole manifest.
module EncodingEdits (replaceOnce) where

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
