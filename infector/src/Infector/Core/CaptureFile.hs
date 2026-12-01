{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The one small file that the wrapper writes for each suite, and its reader in the parent.
The file holds the run id, the suite's command, its working directory, and the observation of its environment.
It never holds a value of an inherited variable under that variable's name.
-}
module Infector.Core.CaptureFile (
    CaptureFile (..),
    encodeCaptureFile,
    decodeCaptureFile,
    CaptureFileFailure (..),
    MemberStep (..),
    JsonType (..),
) where

import Control.Monad (unless, (>=>))
import Data.Aeson (Object, Value, eitherDecodeStrict)
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Core.CaptureProtocol (NameFingerprint (NameFingerprint), RunId (RunId))
import Infector.Core.EnvironmentChange (
    Composition,
    CompositionDefect,
    Observation (Observation, observedChanges, observedRemoved),
    ObservedChange (ObservedComposed, ObservedSet),
    SearchPathItem (AddedSegment, InheritedSegment, InheritedValue),
    composition,
    compositionJson,
 )
import Infector.Core.JsonMembers (
    Defect (AbsentMember, FormatDefect, WrongType),
    Fault (Fault),
    JsonType (ArrayType, IntegerType, ObjectType, StringType),
    MemberStep (ArrayElement, MemberKey),
    arrayOf,
    below,
    formatFault,
    integer,
    member,
    objectOf,
    string,
 )
import Infector.Protocol.Digest (Digest, parseDigest, renderDigest)
import Infector.Protocol.Json (Json (JsonArray, JsonNumber, JsonObject, JsonString), renderJson)

-- | What the wrapper writes about one suite.
type CaptureFile :: Type
data CaptureFile = CaptureFile
    { captureRun :: RunId
    -- ^ The run id of the campaign's salt.
    , captureExecutable :: Text
    -- ^ The suite's executable, as cabal passed it to the wrapper.
    , captureArguments :: [Text]
    -- ^ The arguments after the executable, in order.
    , captureWorkingDirectory :: Text
    -- ^ The directory where cabal ran the wrapper.
    , captureObservation :: Observation
    }
    deriving stock (Eq, Show)

{- | The capture as UTF-8 JSON in the format of 'renderJson'.

The output is one object with the keys @format@, @format-number@, @run@, @executable@, @arguments@, @working-directory@, @set@, @composed@, and @removed@, in that order.
The value of @format@ is @infector-capture@, the value of @format-number@ is 1, and @run@ holds the run id as 16 lowercase hexadecimal digits.
The object @set@ maps each set variable's name to its value.
The object @composed@ maps each composed variable's name to the array of its items, each item in the report's own encoding.
The array @removed@ holds the name fingerprints of the removed variables, each as 16 lowercase hexadecimal digits.
Names and fingerprints follow their ascending order, and every collection stays present when it's empty.
-}
encodeCaptureFile :: CaptureFile -> ByteString
encodeCaptureFile capture =
    renderJson $
        JsonObject
            [ ("format", JsonString captureFormat)
            , ("format-number", JsonNumber captureFormatNumber)
            , ("run", JsonString (renderDigest run))
            , ("executable", JsonString (captureExecutable capture))
            , ("arguments", JsonArray (map JsonString (captureArguments capture)))
            , ("working-directory", JsonString (captureWorkingDirectory capture))
            , ("set", JsonObject [(name, JsonString value) | (name, ObservedSet value) <- changes])
            , ("composed", JsonObject [(name, compositionJson items) | (name, ObservedComposed items) <- changes])
            , ("removed", JsonArray [JsonString (renderDigest fingerprint) | NameFingerprint fingerprint <- Set.toAscList (observedRemoved observation)])
            ]
  where
    RunId run = captureRun capture

    observation :: Observation
    observation = captureObservation capture

    changes :: [(Text, ObservedChange)]
    changes = Map.toAscList (observedChanges observation)

-- | The value of the member @format@ of every capture file.
captureFormat :: Text
captureFormat = "infector-capture"

-- | The value of the member @format-number@ of every capture file.
captureFormatNumber :: Int
captureFormatNumber = 1

{- | Reads exactly the bytes that 'encodeCaptureFile' writes, since the same executable wrote the file moments earlier.
It decodes the bytes, validates the value, encodes the value again, and compares the two encodings.
It validates the format, the format number, every member's JSON type, the digits of the run id and of each fingerprint, and each item's @kind@.
No name may be both set and composed.
Each composition must pass the checked constructor 'composition', and its defect fails the reader with 'InvalidComposition' at the composition's path.
Bytes that differ from the writer's image of their value fail with 'NonCanonicalCapture' at the offset of the first byte that differs.
That covers another layout, an extra member, a repeated key, members in another order, and an unsorted or repeated entry of @removed@.
When more than one rule fails, the reader names one of the failures, and which one stays unspecified.
-}
decodeCaptureFile :: ByteString -> Either CaptureFileFailure CaptureFile
decodeCaptureFile bytes = do
    value <- first (const MalformedCaptureJson) (eitherDecodeStrict bytes)
    capture <- first captureFailure (objectOf captureMembers value)
    let encoded = encodeCaptureFile capture
    if bytes == encoded
        then Right capture
        else Left (NonCanonicalCapture (length (takeWhile id (ByteString.zipWith (==) bytes encoded))))

{- | A value of a capture file at fault at the end of a path from the top-level object.
Its defect gives the failure for the path at fault.
-}
type CaptureFault :: Type
type CaptureFault = Fault ([MemberStep] -> CaptureFileFailure)

captureFailure :: CaptureFault -> CaptureFileFailure
captureFailure (Fault path defect) = case defect of
    AbsentMember -> MissingCaptureMember path
    WrongType jsonType -> WrongCaptureMemberType path jsonType
    FormatDefect failure -> failure path

-- | Reads the members of the top-level object, and before every other member it checks the format and its number.
captureMembers :: Object -> Either CaptureFault CaptureFile
captureMembers members = do
    format <- member "format" string members
    unless (format == captureFormat) (Left (formatFault (const UnknownCaptureFormat)))
    number <- member "format-number" integer members
    unless (number == captureFormatNumber) (Left (formatFault (const (UnsupportedCaptureFormatNumber number))))
    CaptureFile
        <$> member "run" (fmap RunId . digest) members
        <*> member "executable" string members
        <*> member "arguments" (arrayOf string) members
        <*> member "working-directory" string members
        <*> ( Observation
                <$> (changes =<< member "set" (objectOf (entries (fmap ObservedSet . string))) members)
                <*> member "removed" (fmap Set.fromList . arrayOf (fmap NameFingerprint . digest)) members
            )
  where
    changes :: [(Text, ObservedChange)] -> Either CaptureFault (Map Text ObservedChange)
    changes set = do
        composed <- member "composed" (objectOf (entries (fmap ObservedComposed . compositionValue))) members
        case Map.lookupMin (Map.intersection (Map.fromList set) (Map.fromList composed)) of
            Just (name, _) -> Left (formatFault (const (SetAndComposed name)))
            Nothing -> Right (Map.fromList (set <> composed))

-- | Reads an array of items that the checked constructor accepts, whose defect fails at the array's path.
compositionValue :: Value -> Either CaptureFault Composition
compositionValue = arrayOf searchPathItem >=> first (\defect -> formatFault (`InvalidComposition` defect)) . composition

-- | Reads an item, whose member @kind@ decides its other member.
searchPathItem :: Value -> Either CaptureFault SearchPathItem
searchPathItem = objectOf itemMembers
  where
    itemMembers :: Object -> Either CaptureFault SearchPathItem
    itemMembers members = do
        readItem <- member "kind" (string >=> itemOfKind) members
        readItem members

    itemOfKind :: Text -> Either CaptureFault (Object -> Either CaptureFault SearchPathItem)
    itemOfKind kind = case kind of
        "added" -> Right (fmap AddedSegment . member "segment" string)
        "inherited-segment" -> Right (fmap InheritedSegment . member "index" integer)
        "inherited-value" -> Right (const (Right InheritedValue))
        _ -> Left (formatFault UnknownItemKind)

-- | Reads every member of an object with this reader, in the ascending order of the keys.
entries :: forall a. (Value -> Either CaptureFault a) -> Object -> Either CaptureFault [(Text, a)]
entries readValue members = traverse entry (KeyMap.toAscList members)
  where
    entry :: (Key, Value) -> Either CaptureFault (Text, a)
    entry (key, value) = (Key.toText key,) <$> first (below (MemberKey (Key.toText key))) (readValue value)

-- | Reads 16 lowercase hexadecimal digits.
digest :: Value -> Either CaptureFault Digest
digest = string >=> either (const (Left (formatFault InvalidCaptureDigest))) Right . parseDigest

{- | Why bytes aren't a capture file.
A failure names its place by a path of keys and indexes or by an offset, and it holds no string value of the file.
A corrupted file thus never puts part of a set value into a diagnosis.
-}
type CaptureFileFailure :: Type
data CaptureFileFailure
    = -- | The bytes aren't JSON, and the failure drops the parser's message, which quotes the bytes after the error.
      MalformedCaptureJson
    | -- | The member at the end of this path is missing.
      MissingCaptureMember [MemberStep]
    | -- | The member at the end of this path has another JSON type than this one.
      WrongCaptureMemberType [MemberStep] JsonType
    | -- | The format isn't @infector-capture@.
      UnknownCaptureFormat
    | -- | The format number isn't 1 but this number.
      UnsupportedCaptureFormatNumber Int
    | -- | The run id or a fingerprint at the end of this path isn't 16 lowercase hexadecimal digits.
      InvalidCaptureDigest [MemberStep]
    | -- | The item at the end of this path has an unknown kind.
      UnknownItemKind [MemberStep]
    | -- | The items at the end of this path aren't a composition, for this defect.
      InvalidComposition [MemberStep] CompositionDefect
    | -- | This name is both set and composed.
      SetAndComposed Text
    | {- | The bytes differ from the writer's image of their value at this offset counted from 0.
      When the shorter of the two is a prefix of the other, the offset is its length.
      -}
      NonCanonicalCapture Int
    deriving stock (Eq, Show)
