From Corelib Require Import Extraction.
From Stdlib Require Import ExtrHaskellBasic ExtrHaskellNatInteger.
Require Import ReachableDecisions BooleanEquivalence.
Require Import BranchEquivalence.
Require Import IntegerEquivalence GuardPaths GroupDuplicates.

Extraction Language Haskell.
Extract Inductive nat => "Prelude.Integer" [ "0" "Prelude.succ" ]
  "(\atZero atSucc scrutinee -> if scrutinee Prelude.== 0 then atZero () else atSucc (scrutinee Prelude.- 1))".
Set Extraction Output Directory ".".
Extraction "BooleanKernel.hs" equivalent equivalent_branches integer_equivalent schedule exact_positions
  guarded_equivalent scalar_equivalent representative.

Print Assumptions compare_paths_spec.
Print Assumptions boolean_search_decision.
Print Assumptions equivalent_sound.
Print Assumptions classified_selection.
Print Assumptions classified_once.
Print Assumptions no_measurements_skip_suites.
Print Assumptions exact_positions_spec.
Print Assumptions each_position_once.
Print Assumptions branch_search_decision.
Print Assumptions equivalent_branches_sound.
Print Assumptions integer_equivalent_sound.
Print Assumptions skip_suites_iff_all_proven.
Print Assumptions equivalent_branch_results.
Print Assumptions guarded_equivalent_sound.
Print Assumptions guarded_normalization_decision.
Print Assumptions opposite_machine_offset.
Print Assumptions guarded_programs_agree.
Print Assumptions scalar_programs_agree.
Print Assumptions normal_correct.
Print Assumptions scalar_equivalent_sound.
Print Assumptions representative_measured.
Print Assumptions representative_first.
Print Assumptions unproven_measured.
Print Assumptions unique_destination.
