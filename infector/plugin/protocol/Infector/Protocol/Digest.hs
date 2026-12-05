{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The 64-bit digest that names mutants and session files: the first eight bytes of an MD5 digest, written as 16 lowercase hexadecimal digits.
MD5 here is the digest that "GHC.Fingerprint" computes.
-}
module Infector.Protocol.Digest (
    Digest,
    digestOf,
    fingerprintOf,
    fingerprintDigest,
    renderDigest,
    parseDigest,
    DigestRejection (..),
) where

import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.ByteString.Unsafe (unsafeUseAsCStringLen)
import Data.Char (digitToInt, isDigit)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word64)
import Foreign.Ptr (castPtr)
import GHC.Fingerprint (Fingerprint (Fingerprint), fingerprintData)
import Numeric (showHex)
import System.IO.Unsafe (unsafeDupablePerformIO)

-- | The first eight bytes of an MD5 digest, read in digest order.
type Digest :: Type
newtype Digest = Digest Word64
    deriving stock (Eq, Ord, Show)

-- | Why a text isn't exactly 16 lowercase hexadecimal digits.
type DigestRejection :: Type
data DigestRejection
    = EmptyDigest
    | -- | The text has this many characters instead of 16.
      WrongDigestLength Int
    | -- | The character at this zero-based index is a hexadecimal digit from A to F in uppercase.
      UppercaseDigit Int Char
    | -- | The character at this zero-based index isn't a hexadecimal digit.
      NonHexadecimalCharacter Int Char
    deriving stock (Eq, Show)

-- | The first eight bytes of the MD5 digest of the bytes, so that the rendering starts with the first 16 hexadecimal digits that @md5@ prints.
digestOf :: ByteString -> Digest
digestOf = fingerprintDigest . fingerprintOf

-- | The full content fingerprint that GHC stores for a file dependency.
fingerprintOf :: ByteString -> Fingerprint
fingerprintOf bytes = unsafeDupablePerformIO (unsafeUseAsCStringLen bytes (\(start, size) -> fingerprintData (castPtr start) size))

{- | The first word of a fingerprint that "GHC.Fingerprint" computed.
For the fingerprint of some bytes, such as the source hash that GHC keeps for a module, it equals 'digestOf' of those bytes.
-}
fingerprintDigest :: Fingerprint -> Digest
fingerprintDigest (Fingerprint high _) = Digest high

-- | The 16 lowercase hexadecimal digits of a digest, in digest order.
renderDigest :: Digest -> Text
renderDigest (Digest word) = Text.justifyRight digitCount '0' (Text.pack (showHex word ""))

-- | Reads exactly 16 lowercase hexadecimal digits, the inverse of 'renderDigest'.
parseDigest :: Text -> Either DigestRejection Digest
parseDigest text
    | Text.null text = Left EmptyDigest
    | Text.length text /= digitCount = Left (WrongDigestLength (Text.length text))
    | otherwise = Digest <$> foldM addDigit 0 (zip [0 ..] (Text.unpack text))
  where
    addDigit :: Word64 -> (Int, Char) -> Either DigestRejection Word64
    addDigit value (index, character)
        | isDigit character || ('a' <= character && character <= 'f') = Right (value * 16 + fromIntegral (digitToInt character))
        | 'A' <= character && character <= 'F' = Left (UppercaseDigit index character)
        | otherwise = Left (NonHexadecimalCharacter index character)

-- | The number of hexadecimal digits in a rendered digest, two for each of its eight bytes.
digitCount :: Int
digitCount = 16
