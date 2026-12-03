{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE RoleAnnotations #-}

{- | The readers of JSON members that the core's readers of files share, and the paths that name a member at fault.
Each reader of a format keeps its own failure type, and its faults here carry the defects that only its format has.
-}
module Infector.Core.JsonMembers (
    MemberStep (..),
    JsonType (..),
    Fault (..),
    Defect (..),
    formatFault,
    below,
    memberValue,
    member,
    optionalMember,
    objectOf,
    arrayOf,
    string,
    boolean,
    integer,
) where

import Data.Aeson (Object, Value (Array, Bool, Number, Object, String))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.Scientific (toBoundedInteger)
import Data.Text (Text)

-- | One step from an object or an array to a value inside it.
type MemberStep :: Type
data MemberStep
    = -- | The member with this key of an object.
      MemberKey Text
    | -- | The element at this zero-based index of an array.
      ArrayElement Int
    deriving stock (Eq, Show)

-- | The JSON type that a member must have.
type JsonType :: Type
data JsonType
    = ObjectType
    | ArrayType
    | StringType
    | BooleanType
    | -- | A number whose value is an integer within the range of 'Int', in any notation.
      IntegerType
    deriving stock (Eq, Show)

{- | The value at fault at the end of this path from the value read, and what's wrong with it.
The path is empty when the value read is itself at fault.
-}
type Fault :: Type -> Type
data Fault defect = Fault [MemberStep] (Defect defect)

type role Fault representational

-- | What's wrong with a value: a missing member, another JSON type, or a defect of one format.
type Defect :: Type -> Type
data Defect defect
    = -- | The object has no member with the last key of the path.
      AbsentMember
    | -- | The value has another JSON type than this one.
      WrongType JsonType
    | -- | The value breaks a rule of the format that its reader reads.
      FormatDefect defect

type role Defect representational

-- | A defect of the format at the value read itself.
formatFault :: defect -> Fault defect
formatFault defect = Fault [] (FormatDefect defect)

-- | The fault of a value, seen from the object or the array that holds the value.
below :: MemberStep -> Fault defect -> Fault defect
below step (Fault path defect) = Fault (step : path) defect

{- | Reads the member with this key, which must be present, with the path of a fault relative to the member.
An absent member is thus at fault at the empty path.
-}
memberValue :: Text -> (Value -> Either (Fault defect) a) -> Object -> Either (Fault defect) a
memberValue key readValue members = maybe (Left (Fault [] AbsentMember)) readValue (KeyMap.lookup (Key.fromText key) members)

-- | Reads the member with this key, which must be present.
member :: Text -> (Value -> Either (Fault defect) a) -> Object -> Either (Fault defect) a
member key readValue members = first (below (MemberKey key)) (memberValue key readValue members)

-- | Reads the member with this key when it's present.
optionalMember :: Text -> (Value -> Either (Fault defect) a) -> Object -> Either (Fault defect) (Maybe a)
optionalMember key readValue members = traverse (first (below (MemberKey key)) . readValue) (KeyMap.lookup (Key.fromText key) members)

-- | Reads an object with a reader of its members.
objectOf :: (Object -> Either (Fault defect) a) -> Value -> Either (Fault defect) a
objectOf readMembers value = case value of
    Object members -> readMembers members
    _ -> Left (Fault [] (WrongType ObjectType))

-- | Reads an array with a reader of each element, and keeps the order of the elements.
arrayOf :: (Value -> Either (Fault defect) a) -> Value -> Either (Fault defect) [a]
arrayOf readElement value = case value of
    Array elements -> traverse (\(index, element) -> first (below (ArrayElement index)) (readElement element)) (zip [0 ..] (toList elements))
    _ -> Left (Fault [] (WrongType ArrayType))

string :: Value -> Either (Fault defect) Text
string value = case value of
    String text -> Right text
    _ -> Left (Fault [] (WrongType StringType))

boolean :: Value -> Either (Fault defect) Bool
boolean value = case value of
    Bool flag -> Right flag
    _ -> Left (Fault [] (WrongType BooleanType))

-- | Reads a number whose value is an integer within the range of 'Int', in any notation.
integer :: Value -> Either (Fault defect) Int
integer value = case value of
    Number number | Just bounded <- toBoundedInteger number -> Right bounded
    _ -> Left (Fault [] (WrongType IntegerType))
