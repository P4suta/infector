{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

{- | How cabal changed one variable of a suite's environment: the wrapper's observation of the change and the parent's resolution of it.
Each changed variable has exactly one change.
A variable is thus never both set and composed, and a removed variable never has a value.
-}
module Infector.Core.EnvironmentChange (
    VariableChange (..),
    SearchPathItem (..),
    Composition,
    composition,
    compositionItems,
    compositionJson,
    CompositionDefect (..),
    Observation (..),
    ObservedChange (..),
    observeEnvironment,
    ObservationFailure (..),
    Resolution (..),
    resolveObservation,
    ResolutionFailure (..),
    unicodeText,
) where

import Control.Monad (unless)
import Data.Foldable (toList)
import Data.Kind (Type)
import Data.List (elemIndex, findIndex, isPrefixOf, tails)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Semigroup (sconcat)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Core.CaptureProtocol (
    InheritedList,
    NameFingerprint,
    RunId,
    Salt,
    SegmentFingerprint,
    Snapshot,
    inheritedRecords,
    inheritedRun,
    inheritedSeparator,
    isInfectorName,
    joinSegments,
    nameFingerprint,
    runIdOf,
    segmentFingerprint,
    snapshotOf,
    snapshotVariables,
    splitSegments,
 )
import Infector.Protocol.Json (Json (JsonArray, JsonNumber, JsonObject, JsonString))

-- | The one change that cabal made to a variable.
type VariableChange :: Type
data VariableChange
    = -- | Cabal added the variable or replaced its whole value with this text.
      SetTo Text
    | {- | Cabal composed the value from segments of its own and from the inherited value.
      The platform's search-path separator joins the items.
      -}
      ComposedOf Composition
    | -- | The suite didn't have the inherited variable under cabal.
      Removed
    deriving stock (Eq, Show)

{- | The items of a composed value: at least one item, at least one inherited item, and no negative index.
Only 'composition' builds one, so neither the capture file's encoder nor the resolution ever meets another.
-}
type Composition :: Type
newtype Composition = Composition (NonEmpty SearchPathItem)
    deriving stock (Eq, Show)

{- | A composition of these items, or its defect.
A composition needs an item, an inherited item among its items, and no negative index.
The defects never apply together, since an empty list holds no other item and a negative index belongs to an inherited item.
-}
composition :: [SearchPathItem] -> Either CompositionDefect Composition
composition items = case items of
    [] -> Left NoItem
    first : rest
        | Just position <- findIndex hasNegativeIndex items -> Left (NegativeIndex position)
        | not (any isInherited items) -> Left NoInheritedItem
        | otherwise -> Right (Composition (first :| rest))
  where
    hasNegativeIndex :: SearchPathItem -> Bool
    hasNegativeIndex item = case item of
        InheritedSegment index -> index < 0
        _ -> False

    isInherited :: SearchPathItem -> Bool
    isInherited item = case item of
        AddedSegment _ -> False
        _ -> True

-- | The items of a composition, in order.
compositionItems :: Composition -> NonEmpty SearchPathItem
compositionItems (Composition items) = items

{- | The items of a composition as a JSON array in order, the one encoding that the report and the capture file share.
An item is an object whose @kind@ is @added@ beside the text @segment@, @inherited-segment@ beside the number @index@, or @inherited-value@ alone.
-}
compositionJson :: Composition -> Json
compositionJson (Composition items) = JsonArray (map itemJson (toList items))
  where
    itemJson :: SearchPathItem -> Json
    itemJson item = case item of
        AddedSegment segment -> JsonObject [("kind", JsonString "added"), ("segment", JsonString segment)]
        InheritedSegment index -> JsonObject [("kind", JsonString "inherited-segment"), ("index", JsonNumber index)]
        InheritedValue -> JsonObject [("kind", JsonString "inherited-value")]

-- | Why items aren't a composition.
type CompositionDefect :: Type
data CompositionDefect
    = -- | The list holds no item.
      NoItem
    | -- | Every item is an added segment.
      NoInheritedItem
    | -- | The item at this position, counted from 0, is the first with a negative index.
      NegativeIndex Int
    deriving stock (Eq, Show)

-- | One item of a composed value.
type SearchPathItem :: Type
data SearchPathItem
    = -- | A segment that cabal added.
      AddedSegment Text
    | {- | Segment @k@, counted from 0, of the inherited value split at the separator.
      A composition holds no negative index, and an index past the inherited segments makes the resolution fail.
      -}
      InheritedSegment Int
    | -- | Every segment of the inherited value, in order.
      InheritedValue
    deriving stock (Eq, Show)

{- | What the wrapper writes about its environment.
Every text is valid Unicode, and no text is a value or a segment of an inherited variable under that variable's name.
-}
type Observation :: Type
data Observation = Observation
    { observedChanges :: Map Text ObservedChange
    -- ^ Each variable that cabal set or composed, by its name.
    , observedRemoved :: Set NameFingerprint
    -- ^ The name fingerprints of the inherited variables that the wrapper's environment lacks, since the wrapper can't know their names.
    }
    deriving stock (Eq, Show)

-- | The change of a variable that the wrapper can name.
type ObservedChange :: Type
data ObservedChange
    = -- | The variable's whole value, for a variable that isn't inherited or keeps no inherited segment.
      ObservedSet Text
    | -- | The items of a value that keeps at least one inherited segment.
      ObservedComposed Composition
    deriving stock (Eq, Show)

{- | What cabal changed, given the separator, the salt, the inherited list, and the wrapper's own environment.

The inherited list must belong to the salt and the separator.
A list whose run id isn't the salt's fails with 'InheritedListOfAnotherRun', and a list at another separator fails with 'InheritedListOfAnotherSeparator'.
Either failure writes nothing of the environment.

The first entry of a repeated name counts, and a name that starts with @INFECTOR_@ stays out.
The observation sets a name that isn't inherited to its value.
An inherited name whose segment fingerprints equal its record stays out, since cabal didn't change it.
The observation composes an inherited name with other segments.
The whole inherited sequence, found as one contiguous run of segment fingerprints, gives 'InheritedValue' at its first occurrence.
Each other segment with the fingerprint of an inherited segment gives 'InheritedSegment' with the first such index.
Every remaining segment gives 'AddedSegment'.
When the items hold no inherited one, the observation sets the variable to its value instead.
The observation removes an inherited name that the wrapper's environment lacks and writes its name fingerprint.

Under an inherited variable's name, the observation thus never holds that variable's inherited value or one of its segments.
Two limits stay: a segment copied from another variable counts as added text, and so does inherited text inside a longer new segment.

Text that goes to disk must be valid Unicode.
A lone surrogate in a name that goes to disk fails with 'NameNotUnicode', and one in a value or an added segment fails with 'ValueNotUnicode' and the variable's name.
The observation checks a name before its value, so a value failure always carries a valid name.
A lone surrogate in text that stays off the disk, such as the value of an unchanged variable or an inherited segment, fails nothing.
When more than one variable fails, the observation names one of the failures, and which one stays unspecified.
-}
observeEnvironment :: Char -> Salt -> InheritedList -> [(String, String)] -> Either ObservationFailure Observation
observeEnvironment separator salt inherited entries = do
    unless (inheritedRun inherited == runIdOf salt) (Left InheritedListOfAnotherRun)
    unless (inheritedSeparator inherited == separator) (Left InheritedListOfAnotherSeparator)
    changes <- traverse observe (Map.toList wrapper)
    Right
        Observation
            { observedChanges = Map.fromList (catMaybes changes)
            , observedRemoved = Map.keysSet (Map.withoutKeys (inheritedRecords inherited) (Set.map (nameFingerprint salt) (Map.keysSet wrapper)))
            }
  where
    wrapper :: Map String String
    wrapper = snapshotVariables (snapshotOf entries)

    observe :: (String, String) -> Either ObservationFailure (Maybe (Text, ObservedChange))
    observe (name, value) = case Map.lookup (nameFingerprint salt name) (inheritedRecords inherited) of
        Nothing -> Just <$> setTo name value
        Just record
            | map snd segments == toList record -> Right Nothing
            | otherwise -> Just <$> composeFrom (toList record)
      where
        segments :: [(String, SegmentFingerprint)]
        segments = [(segment, segmentFingerprint salt name segment) | segment <- toList (splitSegments separator value)]

        composeFrom :: [SegmentFingerprint] -> Either ObservationFailure (Text, ObservedChange)
        composeFrom record = do
            text <- nameText name
            items <- case findIndex (record `isPrefixOf`) (tails (map snd segments)) of
                Just position -> do
                    before <- traverse (itemOf text) (take position segments)
                    after <- traverse (itemOf text) (drop (position + length record) segments)
                    Right (before <> [InheritedValue] <> after)
                Nothing -> traverse (itemOf text) segments
            either (const (setTo name value)) (\composed -> Right (text, ObservedComposed composed)) (composition items)
          where
            itemOf :: Text -> (String, SegmentFingerprint) -> Either ObservationFailure SearchPathItem
            itemOf text (segment, fingerprint) = case elemIndex fingerprint record of
                Just index -> Right (InheritedSegment index)
                Nothing -> maybe (Left (ValueNotUnicode text)) (Right . AddedSegment) (unicodeText segment)

-- | The change that sets this variable to its value, for a name and a value that are valid Unicode.
setTo :: String -> String -> Either ObservationFailure (Text, ObservedChange)
setTo name value = do
    text <- nameText name
    content <- maybe (Left (ValueNotUnicode text)) Right (unicodeText value)
    Right (text, ObservedSet content)

-- | A name as text, for a name without a lone surrogate.
nameText :: String -> Either ObservationFailure Text
nameText name = maybe (Left NameNotUnicode) Right (unicodeText name)

-- | The text of a string without a lone surrogate, and nothing for a string with one, since the text would replace it.
unicodeText :: String -> Maybe Text
unicodeText string
    | any isSurrogate string = Nothing
    | otherwise = Just (Text.pack string)
  where
    isSurrogate :: Char -> Bool
    isSurrogate character = '\xD800' <= character && character <= '\xDFFF'

-- | Why the wrapper writes nothing about its environment, which names at most a variable and never a value.
type ObservationFailure :: Type
data ObservationFailure
    = -- | A name that goes to disk holds a lone surrogate, so the failure can't name it.
      NameNotUnicode
    | -- | The value of this variable, or one of its added segments, holds a lone surrogate.
      ValueNotUnicode Text
    | -- | The inherited list carries the run id of another salt, under which every inherited variable would look added.
      InheritedListOfAnotherRun
    | -- | The inherited list split its values at another separator, at which the segments of a search path would stop matching.
      InheritedListOfAnotherSeparator
    deriving stock (Eq, Show)

{- | A suite's environment and its changes, which the parent resolves from a capture.
It has no 'Show' instance, since the environment holds inherited values.
-}
type Resolution :: Type
data Resolution = Resolution
    { resolvedChanges :: Map Text VariableChange
    -- ^ The changes that the report lists.
    , resolvedEnvironment :: Map String String
    -- ^ The snapshot with every change applied, which a run of the suite gets.
    }

{- | The changes and the suite's environment, given the separator, the salt, the snapshot, and a capture's run id and observation.

A run id that isn't the salt's run id makes the capture stale.
Each removed fingerprint maps back to the name of the snapshot's variable with that name fingerprint, and an unknown fingerprint fails.
A removed name that isn't valid Unicode fails, since the report keys its changes by text.
A removed name that the same observation also sets or composes fails too, since no wrapper writes such an observation.
'InheritedSegment' @k@ takes segment @k@ of the snapshot's value, and 'InheritedValue' takes all its segments in order.
An index past the segments fails, and so does a composed variable that the snapshot lacks.
A set or composed name that starts with @INFECTOR_@ fails, since no wrapper writes one.
The environment is the snapshot with every set value, every joined composition, and every removed name deleted.
When more than one rule fails, the resolution names one of the failures, and which one stays unspecified.
-}
resolveObservation :: Char -> Salt -> Snapshot -> RunId -> Observation -> Either ResolutionFailure Resolution
resolveObservation separator salt snapshot run observation
    | run /= runIdOf salt = Left StaleCapture
    | otherwise = do
        removed <- traverse removedName (Set.toList (observedRemoved observation))
        resolved <- Map.traverseWithKey resolveChange (observedChanges observation)
        Right
            Resolution
                { resolvedChanges = Map.union (fst <$> resolved) (Map.fromList [(text, Removed) | (_, text) <- removed])
                , resolvedEnvironment =
                    Map.union
                        (Map.fromList [(Text.unpack name, value) | (name, (_, value)) <- Map.toList resolved])
                        (Map.withoutKeys variables (Set.fromList (map fst removed)))
                }
  where
    variables :: Map String String
    variables = snapshotVariables snapshot

    removedName :: NameFingerprint -> Either ResolutionFailure (String, Text)
    removedName fingerprint = case Map.lookup fingerprint names of
        Nothing -> Left (UnknownRemovedName fingerprint)
        Just name -> case unicodeText name of
            Nothing -> Left (RemovedNameNotUnicode fingerprint)
            Just text
                | Map.member text (observedChanges observation) -> Left (RemovedNameAlsoChanged fingerprint)
                | otherwise -> Right (name, text)

    names :: Map NameFingerprint String
    names = Map.fromList [(nameFingerprint salt name, name) | name <- Map.keys variables]

    resolveChange :: Text -> ObservedChange -> Either ResolutionFailure (VariableChange, String)
    resolveChange name change = case change of
        _ | isInfectorName (Text.unpack name) -> Left (InfectorNameChanged name)
        ObservedSet value -> Right (SetTo value, Text.unpack value)
        ObservedComposed composed -> case Map.lookup (Text.unpack name) variables of
            Nothing -> Left (ComposedNotInherited name)
            Just value -> do
                segments <- traverse (itemSegments (splitSegments separator value)) (compositionItems composed)
                Right (ComposedOf composed, joinSegments separator (sconcat segments))
      where
        itemSegments :: NonEmpty String -> SearchPathItem -> Either ResolutionFailure (NonEmpty String)
        itemSegments inherited item = case item of
            AddedSegment segment -> Right (Text.unpack segment :| [])
            InheritedSegment index -> case drop index (toList inherited) of
                segment : _ -> Right (segment :| [])
                [] -> Left (SegmentOutOfRange name index)
            InheritedValue -> Right inherited

-- | Why the parent can't use a capture, which names at most a variable or a fingerprint and never a value.
type ResolutionFailure :: Type
data ResolutionFailure
    = -- | The capture's run id isn't the run id of the salt.
      StaleCapture
    | -- | No variable of the snapshot has this name fingerprint.
      UnknownRemovedName NameFingerprint
    | -- | The name of the removed variable with this fingerprint isn't valid Unicode.
      RemovedNameNotUnicode NameFingerprint
    | -- | This composed variable refers to this index outside the segments of its inherited value.
      SegmentOutOfRange Text Int
    | -- | The observation sets or composes the name of the removed variable with this fingerprint.
      RemovedNameAlsoChanged NameFingerprint
    | -- | The snapshot lacks this composed variable.
      ComposedNotInherited Text
    | -- | The observation sets or composes this name, which starts with @INFECTOR_@, though the wrapper skips every such name.
      InfectorNameChanged Text
    deriving stock (Eq, Show)
