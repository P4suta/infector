From Stdlib Require Import List Bool.
Import ListNotations.

Section Classification.
Context {Id : Type}.
Variable related same_coverage conclusive : Id -> bool.

(* Candidates precede the selected ID in the campaign's ascending order. *)
Definition representative (candidates : list Id) :=
  match find related candidates with
  | Some first => if same_coverage first && conclusive first then Some first else None
  | None => None end.

Theorem representative_measured ids first : representative ids = Some first ->
  In first ids /\ related first = true /\ same_coverage first = true /\ conclusive first = true.
Proof.
  unfold representative. destruct (find related ids) as [k|] eqn:found; try discriminate.
  destruct (same_coverage k && conclusive k) eqn:ok; try discriminate.
  intros [= <-]. apply find_some in found. apply andb_true_iff in ok. tauto.
Qed.

Theorem representative_first ids first : representative ids = Some first ->
  exists earlier later, ids = earlier ++ first :: later /\
    Forall (fun id => related id = false) earlier.
Proof.
  unfold representative. destruct (find related ids) as [k|] eqn:found; try discriminate.
  destruct (same_coverage k && conclusive k); try discriminate.
  intros [= <-]. induction ids as [|head tail IH]; simpl in found; try discriminate.
  destruct (related head) eqn:tested.
  - injection found as <-. exists [], tail. split; constructor.
  - destruct (IH found) as [earlier [later [parts absent]]].
    exists (head :: earlier), later. subst tail. split; simpl; auto.
Qed.

Theorem unproven_measured ids : Forall (fun id => related id = false) ids ->
  representative ids = None.
Proof.
  intros unproved. unfold representative. destruct (find related ids) eqn:found; auto.
  apply find_some in found. rewrite Forall_forall in unproved.
  destruct found as [member yes]. specialize (unproved _ member). congruence.
Qed.

Theorem unique_destination ids : representative ids = None \/
  exists! first, representative ids = Some first.
Proof.
  destruct (representative ids) as [first|].
  - right. exists first. split; congruence.
  - now left.
Qed.
End Classification.

Example different_coverage_requires_measurement :
  representative (fun _ => true) (fun _ => false) (fun _ => true) [1; 2] = None.
Proof. reflexivity. Qed.

Example an_inconclusive_first_requires_measurement :
  representative (fun _ => true) (fun _ => true) (Nat.eqb 2) [1; 2] = None.
Proof. reflexivity. Qed.
