Require Import BooleanEquivalence.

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

Example simultaneous_edits :
  equivalent (Conjoin (Literal false) (Literal false))
             (Conjoin (Literal true) (Literal false)) = true /\
  equivalent (Conjoin (Literal false) (Literal false))
             (Conjoin (Literal false) (Literal true)) = true /\
  equivalent (Conjoin (Literal false) (Literal false))
             (Conjoin (Literal true) (Literal true)) = false.
Proof. repeat split; reflexivity. Qed.
