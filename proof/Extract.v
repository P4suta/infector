From Corelib Require Import Extraction.
From Stdlib Require Import ExtrHaskellBasic ExtrHaskellNatInteger.
Require Import BooleanEquivalence.

Extraction Language Haskell.
Set Extraction Output Directory ".".
Extraction "BooleanKernel.hs" equivalent schedule.

Print Assumptions equivalent_sound.
Print Assumptions classified_selection.
Print Assumptions classified_once.
Print Assumptions no_measurements_skip_suites.
