{-# LANGUAGE OverloadedStrings #-}

{- | Compositions for the tests, built through the checked constructor.
An example's items are always a valid composition, and the generator draws only valid ones.
-}
module CompositionExamples (
    observedComposed,
    composedOf,
    genComposition,
    genItem,
) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Text (Text)
import Generators (genText)
import Hedgehog (Gen)
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Infector.Core.EnvironmentChange (
    Composition,
    ObservedChange (ObservedComposed, ObservedSet),
    SearchPathItem (AddedSegment, InheritedSegment, InheritedValue),
    VariableChange (ComposedOf, SetTo),
    composition,
 )

-- | The observed composition of an example's items, or else a set value that no expectation holds.
observedComposed :: NonEmpty SearchPathItem -> ObservedChange
observedComposed items = either (const (ObservedSet invalid)) ObservedComposed (composition (toList items))

-- | The change to a composition of an example's items, or else a set value that no expectation holds.
composedOf :: NonEmpty SearchPathItem -> VariableChange
composedOf items = either (const (SetTo invalid)) ComposedOf (composition (toList items))

invalid :: Text
invalid = "the items of an example aren't a composition"

-- | A composition of up to five items with nonnegative indexes and at least one inherited item.
genComposition :: Gen Composition
genComposition = Gen.mapMaybe (either (const Nothing) Just . composition . toList . withInherited) (Gen.nonEmpty (Range.linear 1 4) genItem)
  where
    withInherited :: NonEmpty SearchPathItem -> NonEmpty SearchPathItem
    withInherited items = if all isAdded items then items <> (InheritedValue :| []) else items

    isAdded :: SearchPathItem -> Bool
    isAdded item = case item of
        AddedSegment _ -> True
        _ -> False

-- | An item with a nonnegative index.
genItem :: Gen SearchPathItem
genItem = Gen.choice [AddedSegment <$> genText, InheritedSegment <$> Gen.int (Range.linear 0 20), pure InheritedValue]
