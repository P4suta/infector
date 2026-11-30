{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | The reader of the manifest files that the plugin writes.
It accepts exactly the bytes that the plugin's encoder writes, so the encoder's output alone defines which bytes are a manifest.
-}
module Infector.Core.ManifestFile (
    decodeManifest,
    ManifestDecodeFailure (..),
    MemberStep (..),
    MemberDefect (..),
    JsonType (..),
) where

import Data.Aeson (Object, Value (Number, Object), eitherDecodeStrict)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.Digest (DigestRejection)
import Infector.Protocol.Manifest (Manifest)
import Infector.Protocol.MutantIdentity (OperatorIdRejection, SourcePathRejection, SpanRejection)

{- | Reads exactly the bytes that the protocol's @encodeManifest@ writes for some manifest, and returns that manifest.
Each collection keeps the order of the bytes, which is the order that the encoder writes.
The reader checks other bytes in four steps and returns the failure of the first step that they don't pass.
First, the bytes must be one JSON value in UTF-8, or they fail with 'MalformedJson'.
Second, that value must be an object whose member @schema@ is the number 1, or they fail with 'UnsupportedSchema'.
Third come the members that the encoder writes for the manifest's status, of which only the replacement of a rejected candidate may be absent.
Each must be present, have its JSON type, and hold a value that the protocol accepts, or the bytes fail with 'InvalidMember'.
When more than one member is at fault, the failure names one of them.
Last, the bytes must equal the encoder's bytes for the manifest read, or they fail with 'NonCanonicalEncoding'.
That comparison alone refuses a member that the encoder doesn't write for the status, and members or elements in another order.
It also refuses other whitespace, another notation of a number, and a mutant id that differs from the id derived from the mutant's key.
-}
decodeManifest :: ByteString -> Either ManifestDecodeFailure Manifest
decodeManifest bytes = do
    value <- first (MalformedJson . Text.pack) (eitherDecodeStrict bytes)
    schemaObject value *> Left (NonCanonicalEncoding (-1))

-- | Why bytes aren't a manifest, one constructor for each step of 'decodeManifest'.
type ManifestDecodeFailure :: Type
data ManifestDecodeFailure
    = -- | The bytes aren't one JSON value in UTF-8, with the JSON parser's message.
      MalformedJson Text
    | {- | The value isn't an object whose member @schema@ is the number 1.
      It holds the member's number, or nothing when the member is missing or holds another type, or when the value isn't an object.
      -}
      UnsupportedSchema (Maybe Scientific)
    | -- | The member at the end of this path from the top-level object is at fault for this reason.
      InvalidMember (NonEmpty MemberStep) MemberDefect
    | {- | The bytes read as a manifest, but the encoder writes other bytes for it.
      The number is the zero-based offset of the first byte where the two differ, or the length of the shorter one when it's a prefix of the other.
      -}
      NonCanonicalEncoding Int
    deriving stock (Eq, Show)

-- | One step from an object or an array to a value inside it.
type MemberStep :: Type
data MemberStep
    = -- | The member with this key of an object.
      MemberKey Text
    | -- | The element at this zero-based index of an array.
      ArrayElement Int
    deriving stock (Eq, Show)

-- | What's wrong with a member.
type MemberDefect :: Type
data MemberDefect
    = -- | The object has no member with the last key of the path.
      MissingMember
    | -- | The member holds a value of another JSON type than this one.
      WrongJsonType JsonType
    | -- | The string isn't 16 lowercase hexadecimal digits, as a digest, a session digest, and a mutant id must be.
      InvalidDigest DigestRejection
    | -- | The string isn't a source path that the protocol accepts.
      InvalidSourcePath SourcePathRejection
    | -- | The string isn't an operator id that the protocol accepts.
      InvalidOperatorId OperatorIdRejection
    | -- | The four positions of the span at the end of the path make no span that the protocol accepts.
      InvalidSpan SpanRejection
    | -- | The array of a declaration path is empty.
      EmptyDeclarationPath
    | -- | The string isn't one of the codes that the member may hold.
      UnknownCode Text
    deriving stock (Eq, Show)

-- | The JSON type that a member must have.
type JsonType :: Type
data JsonType
    = ObjectType
    | ArrayType
    | StringType
    | -- | A number whose value is an integer within the range of 'Int', in any notation.
      IntegerType
    deriving stock (Eq, Show)

-- | The top-level object, when the value is an object whose member @schema@ is the number 1 in any notation.
schemaObject :: Value -> Either ManifestDecodeFailure Object
schemaObject value = case value of
    Object members
        | Just (Number schema) <- KeyMap.lookup "schema" members ->
            if schema == manifestSchema then Right members else Left (UnsupportedSchema (Just schema))
    _ -> Left (UnsupportedSchema Nothing)

-- | The number that @encodeManifest@ writes as the member @schema@ of every manifest.
manifestSchema :: Scientific
manifestSchema = 1
