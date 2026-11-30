{-# LANGUAGE DerivingStrategies #-}

-- | The readers of JSON members that the core's readers of files share, and the paths that name a member at fault.
module Infector.Core.JsonMembers (
    MemberStep (..),
    JsonType (..),
) where

import Data.Kind (Type)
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
    | -- | A number whose value is an integer within the range of 'Int', in any notation.
      IntegerType
    deriving stock (Eq, Show)
