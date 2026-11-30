{-# LANGUAGE OverloadedStrings #-}

-- | The adapter that discovers targets, runs a gate's tools, and returns the verdict.
module Infector.Policy.Run (runGate) where

import Infector.Policy.Gate (
    Diagnostic (Diagnostic),
    Environment,
    Gate,
    Rejection (Findings),
    Target,
    Verdict (Rejected),
 )

-- | Runs a gate over targets and returns every failure, including a missing tool or target, as a 'Verdict'.
runGate :: Environment -> Gate -> [Target] -> IO Verdict
runGate _ _ _ = pure (Rejected (Findings (Diagnostic "infector-policy: runGate is a stub")))
