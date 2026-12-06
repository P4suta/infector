From Stdlib Require Import List Bool PeanoNat.
Require Import ReachableDecisions BooleanEquivalence.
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

Fixpoint choice_decisions c : decision slot bool slot nat :=
  match c with Opaque n => Finish n
  | Decide test yes no => boolean_with (compile test) (fun b => if b then choice_decisions yes else choice_decisions no)
  end.

Fixpoint choice_nodes c :=
  match c with Opaque _ => 1
  | Decide test yes no => S (nodes test + choice_nodes yes + choice_nodes no) end.

Lemma probe_nodes key c : nodes (probe key c) = choice_nodes c.
Proof. induction c; simpl; congruence. Qed.

Definition label_is key (o : list slot * nat) := (fst o, Nat.eqb (snd o) key).

Lemma probe_observation values key c :
  observe values (boolean_decisions (compile (probe key c))) = label_is key (observe values (choice_decisions c)).
Proof.
  induction c; [reflexivity|]. cbn [probe compile choice_decisions]. unfold boolean_decisions at 1.
  rewrite boolean_with_bind, (observe_boolean_with values (compile test)).
  rewrite (observe_boolean_with values (compile test) (fun b => if b then choice_decisions c1 else choice_decisions c2)).
  destruct (observe values (boolean_decisions (compile test))) as [ds []]; cbn beta iota; unfold boolean_decisions in IHc1, IHc2;
    now rewrite ?IHc1, ?IHc2.
Qed.

Lemma observed_label values c : In (snd (observe values (choice_decisions c))) (labels c).
Proof.
  induction c; [now left|]. cbn [choice_decisions labels]. rewrite observe_boolean_with.
  destruct (observe values (boolean_decisions (compile test))) as [ds []]; apply in_or_app; auto.
Qed.

Lemma probe_accepts key l r : equivalent (probe key l) (probe key r) = true <->
  (within_node_limit (choice_nodes l) && within_node_limit (choice_nodes r) = true) /\
  forall values, label_is key (first_observation [] (observe values (choice_decisions l))) =
                 label_is key (first_observation [] (observe values (choice_decisions r))).
Proof.
  unfold equivalent, boolean_search. rewrite andb_true_iff, !probe_nodes, (boolean_paths_spec _ Bool.eqb_true_iff).
  now setoid_rewrite probe_observation.
Qed.

Definition equivalent_branches l r :=
  within_node_limit (choice_nodes l) && within_node_limit (choice_nodes r) && boolean_paths Nat.eqb (choice_decisions l) (choice_decisions r).

Theorem branch_search_decision l r : equivalent_branches l r =
  forallb (fun key => equivalent (probe key l) (probe key r)) (0 :: labels l).
Proof.
  apply eq_true_iff_eq. unfold equivalent_branches.
  rewrite andb_true_iff, (boolean_paths_spec _ Nat.eqb_eq), forallb_forall. split.
  - intros [bounded all] key _. apply probe_accepts. split; auto. intro values. now rewrite all.
  - intro checked. split.
    + exact (proj1 (proj1 (probe_accepts 0 l r) (checked 0 (or_introl eq_refl)))).
    + intro values. pose proof (observed_label values l) as reached.
      set (left := first_observation [] (observe values (choice_decisions l))).
      set (right := first_observation [] (observe values (choice_decisions r))).
      change (In (snd left) (labels l)) in reached.
      destruct (proj1 (probe_accepts _ l r) (checked (snd left) (or_intror reached))) as [_ indication].
      specialize (indication values). change (label_is (snd left) left = label_is (snd left) right) in indication.
      change (left = right). destruct left as [xs a], right as [ys b]. unfold label_is in indication; simpl in indication.
      rewrite Nat.eqb_refl in indication. injection indication as demands answer.
      symmetry in answer. apply Nat.eqb_eq in answer. now subst.
Qed.

Theorem equivalent_branches_sound l r :
  equivalent_branches l r = true -> forall X (rho : inputs (outcome X)),
  route rho l = route rho r.
Proof.
  rewrite branch_search_decision, forallb_forall. intros checks X rho.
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
