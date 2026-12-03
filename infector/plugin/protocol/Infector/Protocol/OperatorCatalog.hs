{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The built-in replacements and closed Prelude expressions that distinguish them.
module Infector.Protocol.OperatorCatalog (OperatorFamily (..), familyName, OperatorSwap (..), familySwaps, exampleFor) where

import Data.Kind (Type)
import Data.Maybe (listToMaybe)
import Data.Text (Text)

type OperatorFamily :: Type
data OperatorFamily = Arithmetic | ComparisonBoundary | BooleanConnective | FoldMonoid | ListSlice
    deriving stock (Bounded, Enum)

familyName :: OperatorFamily -> Text
familyName family = case family of
    Arithmetic -> "arithmetic-operator"
    ComparisonBoundary -> "comparison-boundary"
    BooleanConnective -> "boolean-connective"
    FoldMonoid -> "fold-monoid"
    ListSlice -> "list-slice"

type OperatorSwap :: Type
data OperatorSwap = OperatorSwap
    { swapVariant :: Text
    , swapOriginal :: Text
    , swapReplacement :: Text
    , swapExample :: Text
    }

familySwaps :: OperatorFamily -> [OperatorSwap]
familySwaps family = case family of
    Arithmetic -> swaps ("plus", "+") ("minus", "-") (infixAt "(2 :: Int)" "1")
    ComparisonBoundary ->
        swaps ("less", "<") ("less-equal", "<=") boundary
            <> swaps ("greater", ">") ("greater-equal", ">=") boundary
    BooleanConnective -> swaps ("and", "&&") ("or", "||") (infixAt "False" "True")
    FoldMonoid ->
        swaps ("all", "all") ("any", "any") (<> " id ([] :: [Bool])")
            <> swaps ("and", "and") ("or", "or") (<> " []")
            <> swaps ("sum", "sum") ("product", "product") (<> " ([] :: [Int])")
    ListSlice -> swaps ("take", "take") ("drop", "drop") (<> " 1 [1,2,3 :: Int]")
  where
    boundary :: Text -> Text
    boundary = infixAt "(18 :: Int)" "18"
    infixAt :: Text -> Text -> Text -> Text
    infixAt left right operator = left <> " " <> operator <> " " <> right
    swaps :: (Text, Text) -> (Text, Text) -> (Text -> Text) -> [OperatorSwap]
    swaps first second apply = [direction first second, direction second first]
      where
        direction (originalName, original) (replacementName, replacement) =
            OperatorSwap (originalName <> "-to-" <> replacementName) original replacement ("(" <> apply original <> ", " <> apply replacement <> ")")

exampleFor :: Text -> Text -> Text -> Text -> Maybe Text
exampleFor operator variant original replacement =
    listToMaybe
        [ swapExample entry
        | family <- [minBound .. maxBound]
        , familyName family == operator
        , entry <- familySwaps family
        , (swapVariant entry, swapOriginal entry, swapReplacement entry) == (variant, original, replacement)
        ]
