{-# LANGUAGE CPP #-}
{-# OPTIONS_GHC -Wno-missing-kind-signatures -Wno-missing-role-annotations -Wno-prepositive-qualified-module #-}

-- Rocq controls the spelling and layout of the included definitions.
{- HLINT ignore "Avoid lambda" -}
{- HLINT ignore "Eta reduce" -}
{- HLINT ignore "Redundant bracket" -}
{- HLINT ignore "Use camelCase" -}
{- HLINT ignore "Use const" -}
{- HLINT ignore "Use lambda-case" -}

-- | Rocq generates the included definitions from the checked Boolean semantics and scheduling policy.
module Infector.Protocol.BooleanKernel (
    Slot (..),
    Expr (..),
    Mode (..),
    Action (..),
    equivalent,
    schedule,
) where

#include "BooleanKernel.inc"
