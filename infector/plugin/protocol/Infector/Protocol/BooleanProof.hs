{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Inputs to the extracted kernel in a bounded prefix notation shared by both packages.
module Infector.Protocol.BooleanProof (
    ProofInput (..),
    certifies,
    certifiesPositions,
    provesRegion,
) where

import Control.Monad (guard)
import Data.Char (isDigit)
import Data.Kind (Type)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Infector.Protocol.BooleanKernel (Expr (Branch, Conjoin, Disjoin, InputVar, Literal, Negate), Slot (A, B, C, D, E, F, G, H), equivalent, exact_positions)
import Infector.Protocol.BooleanKernel qualified as Kernel
import Text.Read (readMaybe)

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
    compareWith (bounded boolean) equivalent before after
certifies count inputs = certifiesPositions count inputs

-- | Check every insertion independently before authorizing a campaign to skip tests.
certifiesPositions :: Int -> [ProofInput] -> Bool
certifiesPositions count inputs =
    count > 0 && exact_positions (toInteger count) (sort positions) && all provesRegion inputs
  where
    positions = [toInteger position | LocatedProof sites _ _ <- inputs, position <- sites]

-- | A successful joint substitution can cover its children in the same syntax tree.
provesRegion :: ProofInput -> Bool
provesRegion (LocatedProof sites before after) = not (null sites) && all (> 0) sites && termsAgree before after
provesRegion ProofInput{} = False

termsAgree :: Text -> Text -> Bool
termsAgree before after
    | Just l <- Text.stripPrefix "@" before, Just r <- Text.stripPrefix "@" after = compareWith (bounded (choice 1)) Kernel.equivalent_branches l r
    | Just l <- Text.stripPrefix "#" before, Just r <- Text.stripPrefix "#" after = compareWith calculation Kernel.integer_equivalent l r
    | otherwise = compareWith (bounded boolean) equivalent before after

compareWith :: (Text -> Maybe a) -> (a -> a -> Bool) -> Text -> Text -> Bool
compareWith decode check l r = liftA2 check (decode l) (decode r) == Just True

bounded :: (String -> Maybe (a, String)) -> Text -> Maybe a
bounded parse source = do
    guard (Text.compareLength source 64 /= GT)
    (result, []) <- parse (Text.unpack source)
    pure result

boolean :: String -> Maybe (Expr, String)
boolean [] = Nothing
boolean (token : rest) = case token of
    't' -> Just (Literal True, rest)
    'f' -> Just (Literal False, rest)
    '!' -> do
        (x, tail') <- boolean rest
        pure (Negate x, tail')
    '&' -> binary Conjoin rest
    '|' -> binary Disjoin rest
    '?' -> do
        (p, branches) <- boolean rest
        binary (Branch p) branches
    _ -> do
        slot <- lookup token (zip "01234567" [A, B, C, D, E, F, G, H])
        pure (InputVar slot, rest)
  where
    binary :: (Expr -> Expr -> Expr) -> String -> Maybe (Expr, String)
    binary constructor operands = do
        (left, rightInput) <- boolean operands
        (right, tail') <- boolean rightInput
        pure (constructor left right, tail')

-- | The branch path identifies the opaque expression in both projections.
choice :: Integer -> String -> Maybe (Kernel.Choice, String)
choice path ('u' : rest) = Just (Kernel.Opaque (2 * path), rest)
choice path ('v' : rest) = Just (Kernel.Opaque (2 * path + 1), rest)
choice path ('?' : rest) = do
    (test, branches) <- boolean rest
    (yes, alternative) <- choice (2 * path) branches
    (no, tail') <- choice (2 * path + 1) alternative
    pure (Kernel.Decide test yes no, tail')
choice _ _ = Nothing

calculation :: Text -> Maybe Kernel.Calculation
calculation source = do
    guard (Text.compareLength source (64 * 81) /= GT)
    tokens <- numericTokens (Text.unpack source)
    guard (length tokens <= 64)
    case tokens of
        Left op : rest | Just comparison <- lookup op [('<', Kernel.Less), ('l', Kernel.AtMost), ('>', Kernel.Greater), ('g', Kernel.AtLeast)] -> do
            (left, remaining) <- number rest
            (right, []) <- number remaining
            pure (Kernel.Compare comparison left right)
        _ -> do
            (n, []) <- number tokens
            pure (Kernel.Quantity n)

numericTokens :: String -> Maybe [Either Char Integer]
numericTokens [] = Just []
numericTokens ('[' : rest) = do
    let (raw, suffix) = break (== ']') rest
        digits = case raw of '-' : unsigned -> unsigned; _ -> raw
    guard (not (null digits) && length digits <= 78 && all isDigit digits)
    value <- readMaybe raw
    guard (abs value < 2 ^ (256 :: Int))
    ']' : tail' <- pure suffix
    (Right value :) <$> numericTokens tail'
numericTokens (symbol : rest) = (Left symbol :) <$> numericTokens rest

number :: [Either Char Integer] -> Maybe (Kernel.Number, [Either Char Integer])
number (Right value : rest) = Just (Kernel.Constant (signed value), rest)
number (Left 'x' : rest) = Just (Kernel.Argument, rest)
number (Left op : rest) = do
    operation <- lookup op [('+', Kernel.Plus), ('-', Kernel.Minus)]
    (left, remaining) <- number rest
    (right, tail') <- number remaining
    pure (operation left right, tail')
number [] = Nothing

-- | Convert a bounded decimal literal to Rocq's signed binary representation.
signed :: Integer -> Kernel.Z
signed n
    | n < 0 = Kernel.Zneg (positive (negate n))
    | n > 0 = Kernel.Zpos (positive n)
    | otherwise = Kernel.Z0
  where
    positive :: Integer -> Kernel.Positive
    positive 1 = Kernel.XH
    positive m
        | odd m = Kernel.XI (positive (m `quot` 2))
        | otherwise = Kernel.XO (positive (m `quot` 2))
