{-# LANGUAGE DerivingStrategies #-}

-- | Inputs to the extracted kernel in a bounded prefix notation shared by both packages.
module Infector.Protocol.BooleanProof (
    ProofInput (..),
    certifies,
    certifiesPositions,
) where

import Control.Monad (guard)
import Data.Kind (Type)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.BooleanKernel (Expr (Branch, Conjoin, Disjoin, InputVar, Literal, Negate), Slot (A, B, C, D, E, F, G, H), equivalent, exact_positions)

-- | The number of simultaneous replacements in one region and its original and edited terms.
type ProofInput :: Type
data ProofInput
    = ProofInput Int Text Text
    | -- | Positions assigned at switch insertion, with both specialized terms.
      LocatedProof [Int] Text Text
    deriving stock (Eq, Show)

-- | Every switched occurrence must belong to a region whose before and after terms agree.
certifies :: Int -> [ProofInput] -> Bool
certifies 1 [ProofInput 1 before after] =
    termsAgree before after
certifies count inputs = certifiesPositions count inputs

-- | Check every insertion independently before authorizing a campaign to skip tests.
certifiesPositions :: Int -> [ProofInput] -> Bool
certifiesPositions count inputs =
    count > 0 && all agrees inputs && exact_positions (toInteger count) (sort positions)
  where
    positions = [toInteger position | LocatedProof sites _ _ <- inputs, position <- sites]
    agrees (LocatedProof sites before after) = not (null sites) && all (> 0) sites && termsAgree before after
    agrees ProofInput{} = False

termsAgree :: Text -> Text -> Bool
termsAgree before after = liftA2 equivalent (term before) (term after) == Just True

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
