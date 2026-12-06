From Stdlib Require Import List Bool.
Import ListNotations.

(* A query forces its operands even when both continuations give the same result. *)
Inductive decision (K V D R : Type) :=
| Finish (value : R)
| Inspect (demands : list D) (key : K) (test : V -> bool)
          (yes no : decision K V D R).
Arguments Finish {K V D R}.
Arguments Inspect {K V D R}.

Definition prepend {D R} (ds : list D) (observation : list D * R) :=
  (ds ++ fst observation, snd observation).

Fixpoint observe {K V D R} (rho : K -> V) (t : decision K V D R) :=
  match t with
  | Finish value => ([],value)
  | Inspect ds k test yes no =>
      prepend ds (if test (rho k) then observe rho yes else observe rho no)
  end.

Lemma observe_ext {K V D R} (f g : K -> V) (t : decision K V D R) :
  (forall k, f k = g k) -> observe f t = observe g t.
Proof. intro same. induction t; simpl; auto. now rewrite same, IHt1, IHt2. Qed.

Section Search.
Context {K V D : Type} (key_eq : forall x y : K, {x=y}+{x<>y}).
Definition domains := K -> list V.
Definition models (env : domains) (rho : K -> V) := forall k, In (rho k) (env k).
Definition inhabited_domains (env : domains) := forall k, env k <> [].

Definition replace_domain (env : domains) (k : K) (xs : list V) : domains :=
  fun j => if key_eq j k then xs else env j.

Definition on_branch (env : domains) k test (check : domains -> bool) :=
  match filter test (env k) with
  | [] => true | x :: xs => check (replace_domain env k (x :: xs)) end.

Definition branches env k test (check : bool -> domains -> bool) :=
  match env k with
  | [v] => check (test v) env
  | _ => on_branch env k test (check true) && on_branch env k (fun v => negb (test v)) (check false)
  end.

Definition joint_branches env k test j other (check : bool -> bool -> domains -> bool) :=
  branches env k test (fun a narrowed => branches narrowed j other (check a)).

Context {S : Type} (step : S -> D -> S).

Definition accumulated {R} seen (o : list D * R) := (fold_left step (fst o) seen, snd o).

Fixpoint every_path {R} (t : decision K V D R) env seen (check : S * R -> bool) :=
  match t with
  | Finish value => check (seen,value)
  | Inspect ds k test yes no =>
      let next := fold_left step ds seen in
      branches env k test (fun answer narrowed => if answer then every_path yes narrowed next check
                                                  else every_path no narrowed next check)
  end.

Fixpoint compare_from {R} (l r : decision K V D R) env xs ys (equal : S * R -> S * R -> bool) {struct l} :=
  match l, r with
  | Finish v,_ => every_path r env ys (equal (xs,v))
  | _,Finish v => every_path l env xs (fun x => equal x (ys,v))
  | Inspect ds k test ly ln, Inspect es j other ry rn =>
      let left := fold_left step ds xs in
      let right := fold_left step es ys in
      joint_branches env k test j other (fun a b narrowed =>
        let rest := if b then ry else rn in
        if a then compare_from ly rest narrowed left right equal
             else compare_from ln rest narrowed left right equal)
  end.

Definition compare_paths {R} env init equal (l r : decision K V D R) :=
  compare_from l r env init init equal.

Lemma models_filter env k test rho :
  models (replace_domain env k (filter test (env k))) rho <->
  models env rho /\ test (rho k) = true.
Proof.
  unfold models, replace_domain. split.
  - intro all. specialize (all k) as at_key. destruct (key_eq k k); try congruence.
    apply filter_In in at_key as [member yes]. split; auto.
    intro j. specialize (all j). destruct (key_eq j k); subst; auto.
  - intros [all yes] j. destruct (key_eq j k); subst; auto.
    apply filter_In; auto.
Qed.

Lemma on_branch_spec env k test check (P : (K -> V) -> Prop) :
  inhabited_domains env ->
  (forall d, inhabited_domains d -> (check d = true <-> forall rho, models d rho -> P rho)) ->
  (on_branch env k test check = true <-> forall rho, models env rho -> test (rho k) = true -> P rho).
Proof.
  intros nonempty checked. unfold on_branch. remember (filter test (env k)) as xs eqn:filtered.
  destruct xs as [|v tail].
  - split; auto. intros _ rho valid yes. exfalso.
    assert (present : In (rho k) (filter test (env k))) by (apply filter_In; auto).
    now rewrite <- filtered in present.
  - rewrite checked.
    + rewrite filtered. setoid_rewrite models_filter. firstorder.
    + intro j. unfold replace_domain. destruct (key_eq j k); [discriminate|apply nonempty].
Qed.

Lemma branches_spec env k test check (P : bool -> (K -> V) -> Prop) :
  inhabited_domains env ->
  (forall b d, inhabited_domains d -> (check b d = true <-> forall rho, models d rho -> P b rho)) ->
  (branches env k test check = true <-> forall rho, models env rho -> P (test (rho k)) rho).
Proof.
  intros full checked. unfold branches.
  assert (split_cases : on_branch env k test (check true) && on_branch env k (fun v => negb (test v)) (check false) = true <->
                        forall rho, models env rho -> P (test (rho k)) rho).
  { rewrite andb_true_iff, (on_branch_spec _ _ _ _ (P true) full (checked true)),
      (on_branch_spec _ _ _ _ (P false) full (checked false)). split.
    - intros [yes no] rho valid. destruct (test (rho k)) eqn:answer; auto.
      apply no; auto. now rewrite answer.
    - intro all. split; intros rho valid answer; specialize (all rho valid).
      + now rewrite answer in all.
      + apply negb_true_iff in answer. now rewrite answer in all. }
  destruct (env k) as [|v [|w tail]] eqn:domain; try exact split_cases.
  rewrite checked by exact full.
  assert (only : forall rho, models env rho -> rho k = v).
  { intros rho valid. specialize (valid k). rewrite domain in valid. simpl in valid; intuition congruence. }
  split; intros all rho valid; specialize (all rho valid); now rewrite (only rho valid) in *.
Qed.

Lemma joint_branches_spec env k test j other check (P : bool -> bool -> (K -> V) -> Prop) :
  inhabited_domains env ->
  (forall a b d, inhabited_domains d -> (check a b d = true <-> forall rho, models d rho -> P a b rho)) ->
  (joint_branches env k test j other check = true <->
   forall rho, models env rho -> P (test (rho k)) (other (rho j)) rho).
Proof.
  intros full checked. unfold joint_branches.
  apply (branches_spec _ _ _ _ (fun a rho => P a (other (rho j)) rho) full).
  intros a d possible. apply (branches_spec _ _ _ _ (P a) possible (checked a)).
Qed.

Lemma accumulated_prepend {R} seen ds (o : list D * R) :
  accumulated seen (prepend ds o) = accumulated (fold_left step ds seen) o.
Proof. unfold accumulated, prepend; simpl. now rewrite fold_left_app. Qed.

Lemma every_path_spec {R} (fallback : V) (t : decision K V D R) : forall env seen check,
  inhabited_domains env ->
  (every_path t env seen check = true <-> forall rho, models env rho -> check (accumulated seen (observe rho t)) = true).
Proof.
  induction t as [v|ds k test yes IH no JH]; intros env seen check full; cbn [every_path observe].
  - split; auto. intro all. apply (all (fun k => hd fallback (env k))).
    intro k. specialize (full k). destruct (env k); simpl; intuition.
  - rewrite (branches_spec _ _ _ _ (fun b rho =>
      check (accumulated (fold_left step ds seen) (observe rho (if b then yes else no))) = true) full).
    2: { intros [] d possible; auto. }
    setoid_rewrite accumulated_prepend. split; intros all rho valid; specialize (all rho valid);
      now destruct (test (rho k)).
Qed.

Lemma compare_from_spec {R} (fallback : V) (l : decision K V D R) : forall r env xs ys equal,
  inhabited_domains env ->
  (compare_from l r env xs ys equal = true <-> forall rho, models env rho ->
    equal (accumulated xs (observe rho l)) (accumulated ys (observe rho r)) = true).
Proof.
  induction l as [v|ds k test ly IH ln JH]; intros r env xs ys equal full.
  - apply (every_path_spec fallback r env ys (equal (xs,v)) full).
  - destruct r as [v|es j other ry rn].
    + apply (every_path_spec fallback (Inspect ds k test ly ln) env xs (fun x => equal x (ys,v)) full).
    + cbn [compare_from observe]. rewrite (joint_branches_spec _ _ _ _ _ _ (fun a b rho =>
        equal (accumulated (fold_left step ds xs) (observe rho (if a then ly else ln)))
              (accumulated (fold_left step es ys) (observe rho (if b then ry else rn))) = true) full).
      2: { intros [] [] d possible; auto. }
      setoid_rewrite accumulated_prepend. split; intros all rho valid; specialize (all rho valid);
        now destruct (test (rho k)), (other (rho j)).
Qed.

Theorem compare_paths_spec {R} (fallback : V) env init equal (l r : decision K V D R) :
  inhabited_domains env ->
  (compare_paths env init equal l r = true <-> forall rho, models env rho ->
    equal (accumulated init (observe rho l)) (accumulated init (observe rho r)) = true).
Proof. apply (compare_from_spec fallback). Qed.
End Search.
