{-# LANGUAGE DerivingStrategies #-}

{- | The pure half of the protocol between the parent @infector@ and the wrapper that cabal runs for each suite.
The two speak only through the environment of the cabal process: the parent adds a salt, the capture directory, and the salted fingerprints of its own environment.
No value of the inherited environment leaves the parent, since the list holds digests only.
The search-path separator is an argument of every function that needs it, because this module imports nothing below @System@.
-}
module Infector.Core.CaptureProtocol (
    Salt,
    saltLength,
    saltFromBytes,
    renderSalt,
    parseSalt,
    SaltRejection (..),
    RunId (..),
    runIdOf,
    NameFingerprint (..),
    SegmentFingerprint (..),
    nameFingerprint,
    segmentFingerprint,
    splitSegments,
    joinSegments,
    Snapshot,
    snapshotOf,
    snapshotVariables,
    isInfectorName,
    InheritedList,
    inheritedListOf,
    inheritedRecords,
    inheritedRun,
    inheritedSeparator,
    inheritedOf,
    renderInherited,
    parseInherited,
    InheritedRejection (..),
    cabalEnvironment,
    CabalEnvironmentFailure (..),
) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as Builder
import Data.Char (chr, digitToInt, intToDigit, isDigit, ord)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (intercalate, isPrefixOf, stripPrefix)
import Data.List.NonEmpty (NonEmpty ((:|)), (<|))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Word (Word8)
import Infector.Protocol.Digest (Digest, digestOf, parseDigest, renderDigest)

-- | The 16 random bytes that salt every fingerprint of one campaign.
type Salt :: Type
newtype Salt = Salt ByteString
    deriving stock (Eq, Show)

-- | A salt from exactly 16 bytes, and nothing from any other number of bytes.
saltFromBytes :: ByteString -> Maybe Salt
saltFromBytes bytes
    | ByteString.length bytes == saltLength = Just (Salt bytes)
    | otherwise = Nothing

-- | The number of bytes in a salt.
saltLength :: Int
saltLength = 16

-- | The salt as 32 lowercase hexadecimal digits, two for each byte in order.
renderSalt :: Salt -> String
renderSalt (Salt bytes) = concatMap hexByte (ByteString.unpack bytes)
  where
    hexByte :: Word8 -> String
    hexByte byte = [intToDigit (fromIntegral (byte `div` 16)), intToDigit (fromIntegral (byte `mod` 16))]

-- | Reads exactly 32 lowercase hexadecimal digits, the inverse of 'renderSalt', and refuses every other text, the empty one included.
parseSalt :: String -> Either SaltRejection Salt
parseSalt text
    | length text == 2 * saltLength && all isLowerHexDigit text = Right (Salt (ByteString.pack (bytesOf text)))
    | otherwise = Left MalformedSalt
  where
    isLowerHexDigit :: Char -> Bool
    isLowerHexDigit character = isDigit character || ('a' <= character && character <= 'f')

    bytesOf :: String -> [Word8]
    bytesOf digits = case digits of
        high : low : rest -> fromIntegral (16 * digitToInt high + digitToInt low) : bytesOf rest
        _ -> []

-- | Why a text isn't a rendered salt.
type SaltRejection :: Type
data SaltRejection = MalformedSalt
    deriving stock (Eq, Show)

-- | The id of one campaign's captures, so a capture with another run id is stale.
type RunId :: Type
newtype RunId = RunId Digest
    deriving stock (Eq, Ord, Show)

-- | The run id of a salt: a digest over the salt in a role of its own, so it never equals a fingerprint.
runIdOf :: Salt -> RunId
runIdOf salt = RunId (saltedDigest runRole salt [])

{- | The digest of a role, the salt, and strings.
The input is one byte for the role, the 16 bytes of the salt, and then each string in order.
A string is the number of its characters in eight bytes and then each character's code point in four bytes, all big-endian.
Every character keeps its own code point, a lone surrogate included, and each string carries its length.
Two different roles, salts, or lists of strings thus never give the same input.
-}
saltedDigest :: Word8 -> Salt -> [String] -> Digest
saltedDigest role (Salt bytes) strings = digestOf (ByteString.toStrict (Builder.toLazyByteString input))
  where
    input :: Builder
    input = Builder.word8 role <> Builder.byteString bytes <> foldMap stringBytes strings

    stringBytes :: String -> Builder
    stringBytes text = Builder.word64BE (fromIntegral (length text)) <> foldMap (Builder.word32BE . fromIntegral . ord) text

-- | The role byte of a run id.
runRole :: Word8
runRole = 0

-- | The salted digest of a variable's name.
type NameFingerprint :: Type
newtype NameFingerprint = NameFingerprint Digest
    deriving stock (Eq, Ord, Show)

-- | The salted digest of one segment of a variable's value, together with the variable's name.
type SegmentFingerprint :: Type
newtype SegmentFingerprint = SegmentFingerprint Digest
    deriving stock (Eq, Ord, Show)

{- | The fingerprint of a variable's name under this salt.
A fingerprint is a digest over the salt, its role, and its strings.
The digest's input encodes each character by its code point, so two strings that differ in any character, a lone surrogate included, hash from different bytes.
No conversion that loses a character comes before the hash.
-}
nameFingerprint :: Salt -> String -> NameFingerprint
nameFingerprint salt name = NameFingerprint (saltedDigest nameRole salt [name])

-- | The role byte of a name fingerprint.
nameRole :: Word8
nameRole = 1

-- | The fingerprint of one segment of the value of the variable with this name, under this salt, in the role of a segment.
segmentFingerprint :: Salt -> String -> String -> SegmentFingerprint
segmentFingerprint salt name segment = SegmentFingerprint (saltedDigest segmentRole salt [name, segment])

-- | The role byte of a segment fingerprint.
segmentRole :: Word8
segmentRole = 2

{- | The segments of a value at the search-path separator, by plain splitting.
Empty segments stay, so the empty value has one empty segment, and joining the segments with the separator gives the value back.
-}
splitSegments :: Char -> String -> NonEmpty String
splitSegments separator value = case break (== separator) value of
    (segment, _ : rest) -> segment <| splitSegments separator rest
    (segment, []) -> segment :| []

-- | Joins segments with the search-path separator, the inverse of 'splitSegments'.
joinSegments :: Char -> NonEmpty String -> String
joinSegments separator segments = intercalate [separator] (toList segments)

{- | The parent's environment without the names that start with @INFECTOR_@, taken once.
The same snapshot serves the fingerprints and the later replay of a suite's environment.
It has no 'Show' instance, so nothing prints an inherited value by accident.
-}
type Snapshot :: Type
newtype Snapshot = Snapshot (Map String String)
    deriving stock (Eq)

-- | The snapshot of these entries, in which the first entry of a repeated name counts and no name starts with @INFECTOR_@.
snapshotOf :: [(String, String)] -> Snapshot
snapshotOf entries = Snapshot (Map.fromListWith (\_ earlier -> earlier) [entry | entry@(name, _) <- entries, not (isInfectorName name)])

-- | Whether a name belongs to infector, which every name that starts with @INFECTOR_@ does.
isInfectorName :: String -> Bool
isInfectorName = isPrefixOf "INFECTOR_"

-- | The variables of a snapshot by their names.
snapshotVariables :: Snapshot -> Map String String
snapshotVariables (Snapshot variables) = variables

{- | For each variable of a snapshot, its name fingerprint and the fingerprints of its value's segments in order.
It holds at least one record, since a list without records would make the wrapper treat every variable as added and write its whole environment.
It also carries the run id of the salt that made its fingerprints and the separator that split its values.
The observation compares both with its own.
A list of another salt would make every variable look added, and a list of another separator would make the segments of a search path stop matching.
Only 'inheritedListOf' builds one, and 'inheritedRecords', 'inheritedRun', and 'inheritedSeparator' give its parts.
It derives no 'Eq', since a derived 'Eq' over a map of nonempty lists makes GHC 9.14.1 warn of a missed specialisation.
-}
type InheritedList :: Type
data InheritedList = InheritedList RunId Char (Map NameFingerprint (NonEmpty SegmentFingerprint))
    deriving stock (Show)

-- | The inherited list of these records under the salt of this run id and at this separator, and nothing for no record.
inheritedListOf :: RunId -> Char -> Map NameFingerprint (NonEmpty SegmentFingerprint) -> Maybe InheritedList
inheritedListOf run separator records
    | Map.null records = Nothing
    | otherwise = Just (InheritedList run separator records)

-- | The records of an inherited list by their name fingerprints.
inheritedRecords :: InheritedList -> Map NameFingerprint (NonEmpty SegmentFingerprint)
inheritedRecords (InheritedList _ _ records) = records

-- | The run id of the salt that made the fingerprints of an inherited list.
inheritedRun :: InheritedList -> RunId
inheritedRun (InheritedList run _ _) = run

-- | The separator at which an inherited list split the values of its variables.
inheritedSeparator :: InheritedList -> Char
inheritedSeparator (InheritedList _ separator _) = separator

-- | The inherited list of a snapshot under the run id of this salt, with segments at this separator, and nothing for a snapshot without variables.
inheritedOf :: Char -> Salt -> Snapshot -> Maybe InheritedList
inheritedOf separator salt (Snapshot variables) =
    inheritedListOf
        (runIdOf salt)
        separator
        ( Map.fromList
            [ (nameFingerprint salt name, segmentFingerprint salt name <$> splitSegments separator value)
            | (name, value) <- Map.toList variables
            ]
        )

{- | The inherited list as one environment string.
It starts with three fields, each followed by a semicolon.
The fields are the version 1, the run id as 16 lowercase hexadecimal digits, and the separator's code point in decimal without a leading zero.
A colon thus gives the field @58@.
It continues with one record per variable in the ascending order of the name fingerprints, separated by commas.
A record is the name fingerprint, an equals sign, and the segment fingerprints in order, separated by full stops, each fingerprint as 16 lowercase hexadecimal digits.
The operating system's limit for one environment string bounds the string's length.
-}
renderInherited :: InheritedList -> String
renderInherited (InheritedList (RunId run) separator records) =
    inheritedVersion
        <> digitsOf run
        <> ";"
        <> show (ord separator)
        <> ";"
        <> intercalate
            ","
            [ digitsOf name <> "=" <> intercalate "." [digitsOf segment | SegmentFingerprint segment <- toList segments]
            | (NameFingerprint name, segments) <- Map.toAscList records
            ]

-- | The version and the semicolon at the start of every rendered inherited list.
inheritedVersion :: String
inheritedVersion = "1;"

-- | The 16 lowercase hexadecimal digits of a digest.
digitsOf :: Digest -> String
digitsOf = Text.unpack . renderDigest

{- | Reads exactly the strings that 'renderInherited' writes and refuses every other string, the empty one included.
It refuses a missing run id or separator and a run id that isn't 16 lowercase hexadecimal digits.
It refuses a code point with a leading zero, a sign, or a value past U+10FFFF.
It refuses a list without a record, records out of their ascending order, a repeated name fingerprint, and a record without a segment.
It refuses a fingerprint of another length, a digit that isn't lowercase hexadecimal, and any byte after the last record.
-}
parseInherited :: String -> Either InheritedRejection InheritedList
parseInherited text = maybe (Left MalformedInheritedList) Right $ do
    fields <- stripPrefix inheritedVersion text
    (run, afterRun) <- field fields
    (codePoint, body) <- field afterRun
    runDigest <- digestFrom run
    separator <- separatorFrom codePoint
    records <- traverse parseRecord (toList (splitSegments ',' body))
    let names = map fst records
    guard (and (zipWith (<) names (drop 1 names)))
    inheritedListOf (RunId runDigest) separator (Map.fromList records)
  where
    field :: String -> Maybe (String, String)
    field rest = case break (== ';') rest of
        (value, ';' : after) -> Just (value, after)
        _ -> Nothing

    -- At most seven decimal digits without a leading zero, so the value can't wrap before the bound.
    separatorFrom :: String -> Maybe Char
    separatorFrom digits = do
        guard (not (null digits) && length digits <= 7 && all isDigit digits && (digits == "0" || take 1 digits /= "0"))
        let value = foldl (\total digit -> 10 * total + digitToInt digit) 0 digits
        guard (value <= ord maxBound)
        Just (chr value)

    parseRecord :: String -> Maybe (NameFingerprint, NonEmpty SegmentFingerprint)
    parseRecord record = case break (== '=') record of
        (name, '=' : segments) -> (,) . NameFingerprint <$> digestFrom name <*> traverse (fmap SegmentFingerprint . digestFrom) (splitSegments '.' segments)
        _ -> Nothing

    digestFrom :: String -> Maybe Digest
    digestFrom digits = either (const Nothing) Just (parseDigest (Text.pack digits))

-- | Why a string isn't a rendered inherited list.
type InheritedRejection :: Type
data InheritedRejection = MalformedInheritedList
    deriving stock (Eq, Show)

{- | The environment of the cabal process: the snapshot plus three variables.
@INFECTOR_CAPTURE_DIR@ holds the capture directory, @INFECTOR_CAPTURE_SALT@ the rendered salt, and @INFECTOR_CAPTURE_INHERITED@ the rendered inherited list of the snapshot.
A snapshot without variables has no inherited list, so it fails with 'SnapshotWithoutVariables'.
-}
cabalEnvironment :: Char -> Salt -> FilePath -> Snapshot -> Either CabalEnvironmentFailure (Map String String)
cabalEnvironment separator salt directory snapshot = case inheritedOf separator salt snapshot of
    Nothing -> Left SnapshotWithoutVariables
    Just inherited ->
        Right
            ( Map.union
                ( Map.fromList
                    [ ("INFECTOR_CAPTURE_DIR", directory)
                    , ("INFECTOR_CAPTURE_SALT", renderSalt salt)
                    , ("INFECTOR_CAPTURE_INHERITED", renderInherited inherited)
                    ]
                )
                (snapshotVariables snapshot)
            )

-- | Why the parent can't start cabal for a capture.
type CabalEnvironmentFailure :: Type
data CabalEnvironmentFailure
    = -- | The snapshot holds no variable, so it has no inherited list.
      SnapshotWithoutVariables
    deriving stock (Eq, Show)
