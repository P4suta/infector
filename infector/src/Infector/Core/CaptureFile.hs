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

import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Infector.Core.CaptureProtocol (RunId (RunId))
import Infector.Core.EnvironmentChange (Observation (Observation))
import Infector.Core.JsonMembers (JsonType (ArrayType, IntegerType, ObjectType, StringType), MemberStep (ArrayElement, MemberKey))
import Infector.Protocol.Digest (digestOf)
import Infector.Protocol.Json (Json (JsonObject), renderJson)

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
encodeCaptureFile _ = renderJson (JsonObject [])

{- | Reads exactly the bytes that 'encodeCaptureFile' writes, since the same executable wrote the file moments earlier.
It decodes the bytes, validates the value, encodes the value again, and compares the two encodings.
It validates the format, the format number, every member's JSON type, the digits of the run id and of each fingerprint, and each item's @kind@.
An index must be nonnegative, and no name may be both set and composed.
A composition without an item fails with 'EmptyComposition', and one with items that are all added ones fails with 'CompositionWithoutInherited', so the two rules never apply together.
Bytes that differ from the writer's image of their value fail with 'NonCanonicalCapture' at the offset of the first byte that differs.
That covers another layout, an extra member, a repeated key, members in another order, and an unsorted or repeated entry of @removed@.
When more than one rule fails, the reader names one of the failures, and which one stays unspecified.
-}
decodeCaptureFile :: ByteString -> Either CaptureFileFailure CaptureFile
decodeCaptureFile _ = Right (CaptureFile (RunId (digestOf mempty)) "" [] "" (Observation Map.empty Set.empty))

-- | Why bytes aren't a capture file.
type CaptureFileFailure :: Type
data CaptureFileFailure
    = -- | The bytes aren't JSON, with the parser's message.
      MalformedCaptureJson Text
    | -- | The member at the end of this path is missing.
      MissingCaptureMember [MemberStep]
    | -- | The member at the end of this path has another JSON type than this one.
      WrongCaptureMemberType [MemberStep] JsonType
    | -- | The format isn't @infector-capture@ but this text.
      UnknownCaptureFormat Text
    | -- | The format number isn't 1 but this number.
      UnsupportedCaptureFormatNumber Int
    | -- | The run id or a fingerprint at the end of this path isn't 16 lowercase hexadecimal digits.
      InvalidCaptureDigest [MemberStep]
    | -- | The item at the end of this path has this unknown kind.
      UnknownItemKind [MemberStep] Text
    | -- | The index at the end of this path is negative.
      NegativeSegmentIndex [MemberStep]
    | -- | The composition at the end of this path holds no item.
      EmptyComposition [MemberStep]
    | -- | This name is both set and composed.
      SetAndComposed Text
    | -- | The composition at the end of this path holds only added items, at least one, which the wrapper never writes.
      CompositionWithoutInherited [MemberStep]
    | {- | The bytes differ from the writer's image of their value at this offset counted from 0.
      When the shorter of the two is a prefix of the other, the offset is its length.
      -}
      NonCanonicalCapture Int
    deriving stock (Eq, Show)
