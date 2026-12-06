Require Import BooleanEquivalence.
Require Import BranchEquivalence.

Definition p := InputVar A.
Definition q := InputVar B.

Example repeated_demand :
  equivalent (Conjoin p p) (Disjoin p p) = true.
Proof. reflexivity. Qed.

Example short_circuit_bottom :
  equivalent (Conjoin (Literal false) (Conjoin p (Literal false)))
             (Disjoin (Literal false) (Conjoin p (Literal false))) = false.
Proof. reflexivity. Qed.

Example first_exception :
  equivalent (Conjoin p q) (Conjoin q p) = false.
Proof. reflexivity. Qed.

Example conditional_demand :
  equivalent (Branch p (Literal false) (Literal true)) (Negate p) = true.
Proof. reflexivity. Qed.

Fixpoint negations (n : nat) :=
  match n with O => p | S rest => Negate (negations rest) end.

Example node_budget :
  equivalent (negations 63) (negations 63) = true /\
  equivalent (negations 64) (negations 64) = false.
Proof. vm_compute. auto. Qed.

Example simultaneous_edits :
  equivalent (Conjoin (Literal false) (Literal false))
             (Conjoin (Literal true) (Literal false)) = true /\
  equivalent (Conjoin (Literal false) (Literal false))
             (Conjoin (Literal false) (Literal true)) = true /\
  equivalent (Conjoin (Literal false) (Literal false))
             (Conjoin (Literal true) (Literal true)) = false.
Proof. repeat split; reflexivity. Qed.

Example opaque_branch :
  let before := Decide p (Opaque 0) (Decide p (Opaque 1) (Opaque 2)) in
  equivalent_branches before (Decide p (Opaque 0) (Decide p (Opaque 3) (Opaque 2))) = true /\
  equivalent_branches before (Decide p (Opaque 3) (Decide p (Opaque 1) (Opaque 2))) = false.
Proof. repeat split; reflexivity. Qed.

Example opaque_repeated_label :
  let same_leaves t := Decide t (Opaque 7) (Opaque 7) in
  equivalent_branches (same_leaves p) (Opaque 7) = false /\
  equivalent_branches (same_leaves (negations 60)) (same_leaves (negations 60)) = true /\
  equivalent_branches (same_leaves (negations 61)) (same_leaves (negations 61)) = false.
Proof. vm_compute. auto. Qed.

Example empty_selection : schedule negb nil = SkipSuites nil.
Proof. reflexivity. Qed.

Example all_proven : schedule negb (false :: nil) = SkipSuites (false :: nil).
Proof. reflexivity. Qed.

Example mixed_selection :
  schedule negb (true :: false :: nil) = RunBaselines (false :: nil) true nil.
Proof. reflexivity. Qed.

Example complete_switch_positions :
  exact_positions 2 (1 :: 2 :: nil) = true /\
  exact_positions 2 (1 :: 1 :: nil) = false /\
  exact_positions 2 (2 :: nil) = false /\
  exact_positions 1 (0 :: nil) = false.
Proof. repeat split; reflexivity. Qed.

From Stdlib Require Import ZArith.
Require Import IntegerEquivalence.

Example affine_edits :
  integer_equivalent (Quantity (Plus Argument (Constant 0%Z)))
                     (Quantity (Minus Argument (Constant 0%Z))) = true /\
  integer_equivalent (Compare Less (Plus Argument Argument) (Constant 1%Z))
                     (Compare AtMost (Plus Argument Argument) (Constant 1%Z)) = true /\
  integer_equivalent (Compare Less Argument (Constant 0%Z))
                     (Compare AtMost Argument (Constant 0%Z)) = false /\
  integer_equivalent (Quantity (Minus Argument Argument)) (Quantity (Constant 0%Z)) = false.
Proof. repeat split; reflexivity. Qed.
