{-# LANGUAGE DerivingStrategies #-}

{- | The items of a variable whose value cabal composed from segments of its own and from the inherited value.
The value joins its items with the platform's search-path separator.
-}
module Infector.Core.SearchPath (
    SearchPathItem (..),
) where

import Data.Kind (Type)
import Data.Text (Text)

-- | One item of a composed variable.
type SearchPathItem :: Type
data SearchPathItem
    = -- | A segment that cabal added.
      AddedSegment Text
    | -- | Segment @k@, counted from 0, of the inherited value split at the separator.
      InheritedSegment Int
    | -- | Every segment of the inherited value, in order.
      InheritedValue
    deriving stock (Eq, Show)
