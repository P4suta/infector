-- | The seed policy that every plugin suite applies to its properties.
module FixedSeed (fixedSeed) where

import Control.Applicative ((<|>))
import Hedgehog.Internal.Property (Skip (SkipNothing))
import Hedgehog.Internal.Seed qualified as Seed
import Test.Tasty.Hedgehog (HedgehogReplay (HedgehogReplay))

{- | Starts every property from one fixed seed, so each run checks the same cases.
A token given with @--hedgehog-replay@ takes precedence, and each failure prints the token that reproduces it.
-}
fixedSeed :: HedgehogReplay -> HedgehogReplay
fixedSeed (HedgehogReplay given) = HedgehogReplay (given <|> Just (SkipNothing, Seed.from 20261130))
