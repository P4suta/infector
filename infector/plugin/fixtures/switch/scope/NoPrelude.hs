{-# LANGUAGE NoImplicitPrelude #-}

module NoPrelude (noPreludeSum) where

import Prelude (Int, (+))

noPreludeSum :: Int -> Int -> Int
noPreludeSum a b = a + b
