From Stdlib Require Import List Bool PeanoNat.
Require Import BooleanEquivalence.
Import ListNotations.

Inductive choice := Opaque (label : nat) | Decide (test : expr) (yes no : choice).

Fixpoint labels (c : choice) :=
  match c with Opaque n => [n] | Decide _ l r => labels l ++ labels r end.

Fixpoint probe (key : nat) (c : choice) :=
  match c with
  | Opaque n => Literal (Nat.eqb n key)
  | Decide test yes no => Branch test (probe key yes) (probe key no)
  end.

Inductive destination (X : Type) := Arrives (n : nat) | Throws (e : X) | Loops.
Arguments Arrives {X}.
Arguments Throws {X}.
Arguments Loops {X}.

Fixpoint route {X} (rho : inputs (outcome X)) (c : choice) : destination X :=
  match c with
  | Opaque n => Arrives n
  | Decide test l r =>
      match evaluate rho test with
      | Value true => route rho l | Value false => route rho r
      | Raised e => Throws e | Diverges => Loops end
  end.

Definition observes {X} key (d : destination X) : outcome X :=
  match d with Arrives n => Value (Nat.eqb n key) | Throws e => Raised e | Loops => Diverges end.

Lemma probe_correct {X} (rho : inputs (outcome X)) key c :
  evaluate rho (probe key c) = observes key (route rho c).
Proof.
  induction c; simpl; auto. destruct (evaluate rho test) as [[]| |]; simpl; auto.
Qed.

Lemma route_label {X} (rho : inputs (outcome X)) c n :
  route rho c = Arrives n -> In n (labels c).
Proof.
  induction c; simpl.
  - intros H. inversion H; auto.
  - destruct (evaluate rho test) as [[]| |]; try discriminate;
      rewrite in_app_iff; intuition.
Qed.

Definition equivalent_branches l r :=
  forallb (fun key => equivalent (probe key l) (probe key r)) (0 :: labels l).

Theorem equivalent_branches_sound l r :
  equivalent_branches l r = true -> forall X (rho : inputs (outcome X)),
  route rho l = route rho r.
Proof.
  unfold equivalent_branches. rewrite forallb_forall. intros checks X rho.
  assert (same : forall key, In key (0 :: labels l) ->
      observes key (route rho l) = observes key (route rho r)).
  { intros key valid. rewrite <- !probe_correct. apply equivalent_sound, checks, valid. }
  pose proof (same 0 (or_introl eq_refl)) as sentinel.
  destruct (route rho l) as [n|err|] eqn:left.
  - specialize (same n (or_intror (route_label rho l n left))).
    destruct (route rho r); simpl in same; try discriminate.
    rewrite Nat.eqb_refl in same. injection same as test.
    symmetry in test. apply Nat.eqb_eq in test. congruence.
  - destruct (route rho r); simpl in sentinel; congruence.
  - destruct (route rho r); simpl in sentinel; congruence.
Qed.

(* Leaves can return values of any type or perform an arbitrary computation. *)
Fixpoint branch_result {X R} (rho : inputs (outcome X)) (leaf : nat -> R)
         (raise : X -> R) (loop : R) (c : choice) : R :=
  match c with
  | Opaque key => leaf key
  | Decide test yes no =>
      match evaluate rho test with
      | Value true => branch_result rho leaf raise loop yes
      | Value false => branch_result rho leaf raise loop no
      | Raised err => raise err
      | Diverges => loop end
  end.

Lemma branch_result_route {X R} (rho : inputs (outcome X)) (leaf : nat -> R) raise loop c :
  branch_result rho leaf raise loop c =
    match route rho c with Arrives key => leaf key | Throws e => raise e | Loops => loop end.
Proof.
  induction c; simpl; auto. destruct (evaluate rho test) as [[]| |]; auto.
Qed.

Theorem equivalent_branch_results l r : equivalent_branches l r = true ->
  forall X R (rho : inputs (outcome X)) (leaf : nat -> R) raise loop,
  branch_result rho leaf raise loop l = branch_result rho leaf raise loop r.
Proof.
  intros same X R rho leaf raise loop. rewrite !branch_result_route.
  now rewrite (equivalent_branches_sound l r same X rho).
Qed.
