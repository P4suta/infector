module Infector.Core.TracedScore (score) where

import Debug.Trace (trace)

score :: Int -> Int -> Int
score killed total = trace "scoring" (killed * 100 `div` max 1 total)
