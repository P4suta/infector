From Corelib Require Import Extraction.
From Stdlib Require Import ExtrHaskellBasic ExtrHaskellNatInteger.
Require Import BooleanEquivalence.

Extraction Language Haskell.
Set Extraction Output Directory ".".
Extraction "BooleanKernel.hs" equivalent schedule.

Print Assumptions equivalent_sound.
Print Assumptions unproved_measured.
Print Assumptions proof_only_never_launches.
