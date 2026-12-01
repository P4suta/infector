{-# LANGUAGE DerivingStrategies #-}

{- | How cabal changed one variable of a suite's environment.
Each changed variable has exactly one change.
A variable is thus never both set and composed, and a removed variable never has a value.
-}
module Infector.Core.EnvironmentChange (
    VariableChange (..),
    SearchPathItem (..),
) where

import Data.Kind (Type)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

-- | The one change that cabal made to a variable.
type VariableChange :: Type
data VariableChange
    = -- | Cabal added the variable or replaced its whole value with this text.
      SetTo Text
    | {- | Cabal composed the value from segments of its own and from the inherited value.
      The platform's search-path separator joins the items.
      -}
      ComposedOf (NonEmpty SearchPathItem)
    | -- | The suite didn't have the inherited variable under cabal.
      Removed
    deriving stock (Eq, Show)

-- | One item of a composed value.
type SearchPathItem :: Type
data SearchPathItem
    = -- | A segment that cabal added.
      AddedSegment Text
    | {- | Segment @k@, counted from 0, of the inherited value split at the separator.
      An index outside the inherited segments, a negative one included, makes the resolution fail, which the capture work implements.
      -}
      InheritedSegment Int
    | -- | Every segment of the inherited value, in order.
      InheritedValue
    deriving stock (Eq, Show)
