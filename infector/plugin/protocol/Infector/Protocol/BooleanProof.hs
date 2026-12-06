{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Inputs to the extracted kernel in a bounded prefix notation shared by both packages.
module Infector.Protocol.BooleanProof (
    ProofInput (..),
    certifies,
    certifiesPositions,
    provesRegion,
    provesPair,
    certifiesPair,
    pathEvidence,
    RuleScope (..),
    encodeRuleScope,
    readRuleScope,
) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Kind (Type)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Infector.Protocol.BooleanKernel (Expr (Branch, Conjoin, Disjoin, InputVar, Literal, Negate), Slot (A, B, C, D, E, F, G, H), equivalent, exact_positions)
import Infector.Protocol.BooleanKernel qualified as Kernel
import Infector.Protocol.Digest (Digest, renderDigest)
import Infector.Protocol.MutantIdentity (MutantId)
import Infector.Protocol.Session (SessionDigest, renderSessionDigest)
import Text.Read (readMaybe)

-- | The number of simultaneous replacements in one region and its original and edited terms.
type ProofInput :: Type
data ProofInput
    = ProofInput Int Text Text
    | -- | Positions assigned at switch insertion, with both specialized terms.
      LocatedProof [Int] Text Text
    | -- | Two independent activations in one typed condition, with each ID's switch positions.
      PeerProof MutantId [Int] [Int] Text Text
    deriving stock (Eq, Show)

-- | Every switched occurrence must belong to a region whose before and after terms agree.
certifies :: Int -> [ProofInput] -> Bool
certifies 1 [ProofInput 1 before after] =
    compareWith (bounded boolean) equivalent before after
certifies count inputs = certifiesPositions count inputs

-- | Check every insertion independently before authorizing a campaign to skip tests.
certifiesPositions :: Int -> [ProofInput] -> Bool
certifiesPositions count inputs =
    count > 0 && exact_positions (toInteger count) (sort positions) && all provesRegion originals
  where
    originals = [input | input <- inputs, case input of PeerProof{} -> False; _ -> True]
    positions = [toInteger position | LocatedProof sites _ _ <- originals, position <- sites]

-- | A successful joint substitution can cover its children in the same syntax tree.
provesRegion :: ProofInput -> Bool
provesRegion (LocatedProof sites before after) = not (null sites) && all (> 0) sites && termsAgree before after
provesRegion _ = False

-- | Only compare independent specializations of a completely projected condition.
provesPair :: ProofInput -> Bool
provesPair (PeerProof _ ls rs left right) =
    not (null ls || null rs) && Text.isPrefixOf "%" left && Text.isPrefixOf "%" right && termsAgree left right
provesPair _ = False

-- | Check both occurrence inventories before sharing a measurement.
certifiesPair :: MutantId -> Int -> Int -> [ProofInput] -> Bool
certifiesPair peer leftCount rightCount inputs =
    covers leftCount (concat left) && covers rightCount (concat right) && all provesPair witnesses
  where
    witnesses = [p | p@(PeerProof key _ _ _ _) <- inputs, key == peer]
    (left, right) = unzip [(ls, rs) | PeerProof _ ls rs _ _ <- witnesses]
    covers :: Int -> [Int] -> Bool
    covers count = exact_positions (toInteger count) . sort . map toInteger

-- | Guarded paths, multivariate arithmetic and pair certificates require manifest schema 4.
pathEvidence :: ProofInput -> Bool
pathEvidence PeerProof{} = True
pathEvidence (LocatedProof _ before _) = any (`Text.isPrefixOf` before) ["%", "~"]
pathEvidence ProofInput{} = False

termsAgree :: Text -> Text -> Bool
termsAgree before after
    | Just l <- Text.stripPrefix "%" before, Just r <- Text.stripPrefix "%" after = compareWith (complete (guardPath 1)) Kernel.guarded_equivalent l r
    | Just l <- Text.stripPrefix "~" before, Just r <- Text.stripPrefix "~" after = compareWith (complete scalar) Kernel.scalar_equivalent l r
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
    binary constructor source = do
        (left, rightInput) <- boolean source
        (right, tail') <- boolean rightInput
        pure (constructor left right, tail')

-- | The branch path identifies the opaque expression in both projections.
choice :: Integer -> String -> Maybe (Kernel.Choice, String)
choice address ('u' : rest) = Just (Kernel.Opaque (2 * address), rest)
choice address ('v' : rest) = Just (Kernel.Opaque (2 * address + 1), rest)
choice address ('?' : rest) = do
    (test, branches) <- boolean rest
    (yes, alternative) <- choice (2 * address) branches
    (no, tail') <- choice (2 * address + 1) alternative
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

type Tokens :: Type
type Tokens = [Either Char Integer]

complete :: (Tokens -> Maybe (a, Tokens)) -> Text -> Maybe a
complete parser source = do
    guard (Text.compareLength source (64 * 81) /= GT)
    tokens <- numericTokens (Text.unpack source)
    guard (length tokens <= 64)
    (result, []) <- parser tokens
    pure result

scalar :: Tokens -> Maybe (Kernel.Scalar, Tokens)
scalar (Right n : rest) = Just (Kernel.Whole (signed n), rest)
scalar (Left c : rest)
    | Just slot <- lookup c (zip "01234567" [A, B, C, D, E, F, G, H]) = Just (Kernel.Bound slot, rest)
    | Just op <- lookup c [('+', Kernel.Add), ('-', Kernel.Sub)] = operands scalar op rest
scalar _ = Nothing

operands :: (Tokens -> Maybe (a, Tokens)) -> (a -> a -> b) -> Tokens -> Maybe (b, Tokens)
operands parse op rest = do
    (l, more) <- parse rest
    (r, tail') <- parse more
    pure (op l r, tail')

predicate :: Tokens -> Maybe (Kernel.Predicate, Tokens)
predicate (Left c : rest)
    | Just truth <- lookup c [('t', True), ('f', False)] = Just (Kernel.Truth truth, rest)
    | c == '!' = do
        (p, tail') <- predicate rest
        pure (Kernel.Complement p, tail')
    | Just op <- lookup c [('&', Kernel.BothOf), ('|', Kernel.EitherOf)] = operands predicate op rest
    | Just op <- lookup c [('<', Kernel.Below), ('l', Kernel.Through), ('>', Kernel.Above), ('g', Kernel.From), ('=', Kernel.EqualTo), ('/', Kernel.Different)] = operands scalar (Kernel.Relation op) rest
predicate _ = Nothing

guardPath :: Integer -> Tokens -> Maybe (Kernel.Path, Tokens)
guardPath label (Left 'u' : rest) = Just (Kernel.Destination (4 * label), rest)
guardPath label (Left 'v' : rest) = Just (Kernel.Destination (4 * label + 1), rest)
guardPath label (Left 'P' : rest) = do
    (p, more) <- predicate rest
    pure (Kernel.Guard p (Kernel.Destination (4 * label + 2)) (Kernel.Destination (4 * label + 3)), more)
guardPath label (Left '?' : rest) = do
    (p, branches) <- predicate rest
    (yes, alternative) <- guardPath (4 * label) branches
    (no, tail') <- guardPath (4 * label + 1) alternative
    pure (Kernel.Guard p yes no, tail')
guardPath label (Left 'C' : Left 'c' : rest) = do
    (l, more) <- scalar rest
    (r, branches) <- scalar more
    (lt, equality) <- guardPath (4 * label) branches
    (eq, greater) <- guardPath (4 * label + 1) equality
    (gt, tail') <- guardPath (4 * label + 2) greater
    pure (Kernel.Guard (Kernel.Relation Kernel.Below l r) lt (Kernel.Guard (Kernel.Relation Kernel.EqualTo l r) eq gt), tail')
guardPath _ _ = Nothing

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

-- | Effective flags and nonstandard imports printed by the compiler for one interface.
type RuleScope :: Type
data RuleScope = RuleScope Bool (Maybe [Text])

-- | Bind the compiler's observations to this plugin and session.
encodeRuleScope :: Digest -> SessionDigest -> RuleScope -> ByteString
encodeRuleScope build session (RuleScope disabled imports) =
    encodeUtf8 (Text.unlines ([renderDigest build, renderSessionDigest session, if disabled then "disabled" else "enabled"] <> maybe ["rules"] ("imports" :) imports))

-- | Reject stale or malformed compiler observations before consulting their imports.
readRuleScope :: Digest -> SessionDigest -> ByteString -> Maybe RuleScope
readRuleScope build session bytes = do
    source <- either (const Nothing) Just (decodeUtf8' bytes)
    plugin : current : flag : rest <- pure (Text.lines source)
    guard (plugin == renderDigest build && current == renderSessionDigest session)
    disabled <- lookup flag [("disabled", True), ("enabled", False)]
    case rest of
        ["rules"] -> pure (RuleScope disabled Nothing)
        "imports" : units -> pure (RuleScope disabled (Just units))
        _ -> Nothing
