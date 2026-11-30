module Infector.Core.SurvivorTally (survivorTally) where

import Control.Monad (guard)
import Data.Functor ((<&>))
import Data.List.NonEmpty (NonEmpty, nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Numeric.Natural (Natural)

survivorTally :: Natural -> [(String, Bool)] -> Maybe (NonEmpty (String, Natural))
survivorTally threshold outcomes = do
    guard (threshold > 0)
    nonEmpty (Map.toList (Map.filter (>= threshold) tally)) <&> NonEmpty.sortWith snd
  where
    tally :: Map String Natural
    tally = Map.fromListWith (+) [(name, 1) | (name, True) <- outcomes]
