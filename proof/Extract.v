From Corelib Require Import Extraction.
From Stdlib Require Import ExtrHaskellBasic ExtrHaskellNatInteger.
Require Import BooleanEquivalence.
Require Import BranchEquivalence.
Require Import IntegerEquivalence.

Extraction Language Haskell.
Set Extraction Output Directory ".".
Extraction "BooleanKernel.hs" equivalent equivalent_branches integer_equivalent schedule exact_positions.

Print Assumptions equivalent_sound.
Print Assumptions classified_selection.
Print Assumptions classified_once.
Print Assumptions no_measurements_skip_suites.
Print Assumptions exact_positions_spec.
Print Assumptions each_position_once.
Print Assumptions equivalent_branches_sound.
Print Assumptions integer_equivalent_sound.
Print Assumptions skip_suites_iff_all_proven.
Print Assumptions equivalent_branch_results.
