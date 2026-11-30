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

import Control.Monad ((>=>))
import Data.Aeson (Object, Value (Array, Number, Object, String), eitherDecodeStrict)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty ((:|)), nonEmpty)
import Data.Scientific (Scientific, toBoundedInteger)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.Digest (DigestRejection, parseDigest)
import Infector.Protocol.Manifest (
    Instrumentation (Instrumentation),
    Manifest (Manifest),
    ModuleOutcome (Instrumented, InternalError),
    MutantRecord (MutantRecord),
    PluginIdentity (PluginIdentity),
    RejectedCandidate (RejectedCandidate),
    SkippedRegion (SkippedRegion),
    SourceFile (SourceFile),
    encodeManifest,
    parseRejectionReason,
    parseSkipReason,
 )
import Infector.Protocol.MutantIdentity (
    OperatorId,
    OperatorIdRejection,
    SourcePathRejection,
    SourceSpan,
    SpanRejection,
    parseMutantId,
    parseOperatorId,
    parseSourcePath,
    sourceSpan,
 )
import Infector.Protocol.Session (parseSessionDigest)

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
    members <- schemaObject value
    manifest <- first invalidMember (manifestHeader members <*> moduleOutcome members)
    canonical bytes manifest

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

-- | The members that every manifest holds before its status, as a manifest that still needs its outcome.
manifestHeader :: Object -> Either MemberFault (ModuleOutcome -> Manifest)
manifestHeader members =
    Manifest
        <$> member "plugin" (objectOf pluginIdentity) members
        <*> member "session" (digestWith parseSessionDigest) members
        <*> member "unit" string members
        <*> member "module" string members
        <*> member "source" (objectOf sourceFile) members

pluginIdentity :: Object -> Either MemberFault PluginIdentity
pluginIdentity members = PluginIdentity <$> member "version" string members <*> member "build" (digestWith parseDigest) members

sourceFile :: Object -> Either MemberFault SourceFile
sourceFile members = SourceFile <$> member "path" (stringWith (first InvalidSourcePath . parseSourcePath)) members <*> member "hash" (digestWith parseDigest) members

-- | What the plugin did with a module, which decides the members that follow the member @status@.
type Status :: Type
data Status = InstrumentedStatus | InternalErrorStatus

parseStatus :: Text -> Maybe Status
parseStatus text = lookup text [("instrumented", InstrumentedStatus), ("internal-error", InternalErrorStatus)]

-- | The member @status@ and the members that it decides.
moduleOutcome :: Object -> Either MemberFault ModuleOutcome
moduleOutcome members = do
    status <- member "status" (code parseStatus) members
    case status of
        InstrumentedStatus -> Instrumented <$> instrumentation members
        InternalErrorStatus -> InternalError <$> member "detail" string members

instrumentation :: Object -> Either MemberFault Instrumentation
instrumentation members =
    Instrumentation
        <$> member "mutants" (arrayOf (objectOf mutantRecord)) members
        <*> member "rejected" (arrayOf (objectOf rejectedCandidate)) members
        <*> member "skipped-regions" (arrayOf (objectOf skippedRegion)) members

{- | A mutant, whose member @id@ only has to be a mutant id at this step.
The comparison with the encoder's bytes refuses an id that differs from the id derived from the mutant's key.
-}
mutantRecord :: Object -> Either MemberFault MutantRecord
mutantRecord members =
    member "id" (digestWith parseMutantId) members
        *> ( MutantRecord
                <$> member "operator" operatorId members
                <*> member "variant" string members
                <*> member "span" spanValue members
                <*> member "original" string members
                <*> member "replacement" string members
                <*> member "declaration-path" declarationPath members
                <*> member "occurrences" integer members
           )

-- | A rejected candidate, whose member @replacement@ alone may be absent.
rejectedCandidate :: Object -> Either MemberFault RejectedCandidate
rejectedCandidate members =
    RejectedCandidate
        <$> member "operator" operatorId members
        <*> member "variant" string members
        <*> member "span" spanValue members
        <*> member "original" string members
        <*> optionalMember "replacement" string members
        <*> member "reason" (code parseRejectionReason) members
        <*> member "detail" string members

skippedRegion :: Object -> Either MemberFault SkippedRegion
skippedRegion members = SkippedRegion <$> member "span" spanValue members <*> member "reason" (code parseSkipReason) members

operatorId :: Value -> Either ValueFault OperatorId
operatorId = stringWith (first InvalidOperatorId . parseOperatorId)

-- | Reads a span whose four positions are integers that make a span that the protocol accepts.
spanValue :: Value -> Either ValueFault SourceSpan
spanValue = objectOf positions >=> first (ValueFault [] . InvalidSpan)
  where
    positions :: Object -> Either MemberFault (Either SpanRejection SourceSpan)
    positions members = sourceSpan <$> member "start-line" integer members <*> member "start-column" integer members <*> member "end-line" integer members <*> member "end-column" integer members

declarationPath :: Value -> Either ValueFault (NonEmpty Text)
declarationPath = arrayOf string >=> maybe (Left (ValueFault [] EmptyDeclarationPath)) Right . nonEmpty

-- | The member at fault at the end of this path from an object, and what's wrong with it.
type MemberFault :: Type
data MemberFault = MemberFault (NonEmpty MemberStep) MemberDefect

{- | The value at fault at the end of this path from the value read, and what's wrong with it.
The path is empty when the value read is itself at fault.
-}
type ValueFault :: Type
data ValueFault = ValueFault [MemberStep] MemberDefect

invalidMember :: MemberFault -> ManifestDecodeFailure
invalidMember (MemberFault path defect) = InvalidMember path defect

-- | Reads the member with this key, which must be present.
member :: Text -> (Value -> Either ValueFault a) -> Object -> Either MemberFault a
member key readValue members = optionalMember key readValue members >>= maybe (Left (MemberFault (MemberKey key :| []) MissingMember)) Right

-- | Reads the member with this key when it's present.
optionalMember :: Text -> (Value -> Either ValueFault a) -> Object -> Either MemberFault (Maybe a)
optionalMember key readValue members = traverse (first (\(ValueFault path defect) -> MemberFault (MemberKey key :| path) defect) . readValue) (KeyMap.lookup (Key.fromText key) members)

-- | Reads an object with a reader of its members.
objectOf :: (Object -> Either MemberFault a) -> Value -> Either ValueFault a
objectOf readMembers value = case value of
    Object members -> first (\(MemberFault path defect) -> ValueFault (toList path) defect) (readMembers members)
    _ -> Left (ValueFault [] (WrongJsonType ObjectType))

-- | Reads an array with a reader of each element, and keeps the order of the elements.
arrayOf :: forall a. (Value -> Either ValueFault a) -> Value -> Either ValueFault [a]
arrayOf readElement value = case value of
    Array elements -> traverse elementAt (zip [0 ..] (toList elements))
    _ -> Left (ValueFault [] (WrongJsonType ArrayType))
  where
    elementAt :: (Int, Value) -> Either ValueFault a
    elementAt (index, element) = first (\(ValueFault path defect) -> ValueFault (ArrayElement index : path) defect) (readElement element)

string :: Value -> Either ValueFault Text
string value = case value of
    String text -> Right text
    _ -> Left (ValueFault [] (WrongJsonType StringType))

-- | Reads a number whose value is an integer within the range of 'Int', in any notation.
integer :: Value -> Either ValueFault Int
integer value = case value of
    Number number | Just bounded <- toBoundedInteger number -> Right bounded
    _ -> Left (ValueFault [] (WrongJsonType IntegerType))

-- | Reads a string that this parser accepts.
stringWith :: (Text -> Either MemberDefect a) -> Value -> Either ValueFault a
stringWith parse = string >=> first (ValueFault []) . parse

-- | Reads a string of 16 lowercase hexadecimal digits with this parser of the protocol.
digestWith :: (Text -> Either DigestRejection a) -> Value -> Either ValueFault a
digestWith parse = stringWith (first InvalidDigest . parse)

-- | Reads a string that's one of the codes that this parser knows.
code :: (Text -> Maybe a) -> Value -> Either ValueFault a
code parse = stringWith (\text -> maybe (Left (UnknownCode text)) Right (parse text))

-- | The manifest read, when the bytes are exactly the encoder's bytes for it.
canonical :: ByteString -> Manifest -> Either ManifestDecodeFailure Manifest
canonical bytes manifest
    | bytes == encoded = Right manifest
    | otherwise = Left (NonCanonicalEncoding (length (takeWhile id (ByteString.zipWith (==) bytes encoded))))
  where
    encoded :: ByteString
    encoded = encodeManifest manifest
