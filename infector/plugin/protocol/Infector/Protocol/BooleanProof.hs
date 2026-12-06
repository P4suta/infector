{-# LANGUAGE DerivingStrategies #-}

-- | Inputs to the extracted kernel in a bounded prefix notation shared by both packages.
module Infector.Protocol.BooleanProof (
    ProofInput (..),
    certifies,
    Mode (..),
    Action (..),
    schedule,
) where

import Control.Monad (guard)
import Data.Kind (Type)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.BooleanKernel (Action (Equivalent, RequiresRun, RunTests), Expr (Branch, Conjoin, Disjoin, InputVar, Literal, Negate), Mode (Measure, ProveOnly), Slot (A, B, C, D, E, F, G, H), equivalent, schedule)

-- | The number of simultaneous replacements in one region and its original and edited terms.
type ProofInput :: Type
data ProofInput = ProofInput Int Text Text
    deriving stock (Eq, Show)

-- | Every switched occurrence must belong to a region whose before and after terms agree.
certifies :: Int -> [ProofInput] -> Bool
certifies occurrences inputs =
    occurrences > 0
        && sum [toInteger count | ProofInput count _ _ <- inputs] == toInteger occurrences
        && all checked inputs
  where
    checked (ProofInput count before after) =
        count > 0 && liftA2 equivalent (term before) (term after) == Just True

-- | Each character encodes one node, including the eight variable identities.
term :: Text -> Maybe Expr
term source = do
    guard (Text.compareLength source 64 /= GT)
    (tree, []) <- parse (Text.unpack source)
    pure tree
  where
    parse :: String -> Maybe (Expr, String)
    parse [] = Nothing
    parse (token : rest) = case token of
        't' -> Just (Literal True, rest)
        'f' -> Just (Literal False, rest)
        '!' -> do
            (x, tail') <- parse rest
            pure (Negate x, tail')
        '&' -> binary Conjoin rest
        '|' -> binary Disjoin rest
        '?' -> do
            (p, branches) <- parse rest
            binary (Branch p) branches
        _ -> do
            slot <- lookup token (zip "01234567" [A, B, C, D, E, F, G, H])
            pure (InputVar slot, rest)
    binary :: (Expr -> Expr -> Expr) -> String -> Maybe (Expr, String)
    binary constructor rest = do
        (left, rightInput) <- parse rest
        (right, tail') <- parse rightInput
        pure (constructor left right, tail')
