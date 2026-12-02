{- | The compile-based tests of the plugin, which run GHC in this process through the @ghc@ library.
The suite refuses to start unless it runs in the plugin package directory with the GHC that compiled it.
-}
module Main (main) where

import AbsorbedFailureTests (absorbedFailureTests)
import ActivationTests (activationTests)
import BaselineTests (baselineTests)
import FatalFailureTests (fatalFailureTests)
import FixedSeed (fixedSeed)
import Harness.Session (newHarness)
import HarnessTests (harnessTests)
import LazinessTests (lazinessTests)
import ManifestTests (manifestTests)
import ModuleIdentityTests (moduleIdentityTests)
import NeutralityTests (neutralityTests)
import NonCandidateTests (nonCandidateTests)
import ObservationTests (observationTests)
import PluginIdentityTests (pluginIdentityTests)
import RecompilationTests (recompilationTests)
import RejectionTests (rejectionTests)
import SeparateFormTests (separateFormTests)
import SweepTests (sweepTests)
import Test.Tasty (adjustOption, defaultMain, testGroup)
import TraceTests (traceTests)
import TraversalTests (traversalTests)
import UncoveredTests (uncoveredTests)

main :: IO ()
main = do
    harness <- newHarness
    defaultMain . adjustOption fixedSeed $
        testGroup
            "infector-plugin compile"
            [ harnessTests harness
            , observationTests harness
            , baselineTests harness
            , manifestTests harness
            , moduleIdentityTests harness
            , fatalFailureTests harness
            , recompilationTests
            , pluginIdentityTests
            , traversalTests harness
            , separateFormTests harness
            , activationTests harness
            , neutralityTests harness
            , rejectionTests harness
            , nonCandidateTests harness
            , uncoveredTests harness
            , absorbedFailureTests harness
            , traceTests harness
            , lazinessTests harness
            , sweepTests harness
            ]
