From Stdlib Require Import List Bool Arith PeanoNat Permutation.
Require Import ReachableDecisions.
Import ListNotations.

Inductive slot := A | B | C | D | E | F | G | H.

Definition slot_eq (x y : slot) : {x = y} + {x <> y}.
Proof. decide equality. Defined.

Record inputs (T : Type) := Inputs
  { a : T; b : T; c : T; d : T; e : T; f : T; g : T; h : T }.
Arguments Inputs {T}.

Definition fetch {T} (rho : inputs T) (i : slot) : T :=
  match rho with
  | Inputs va vb vc vd ve vf vg vh =>
    match i with A => va | B => vb | C => vc | D => vd
               | E => ve | F => vf | G => vg | H => vh end
  end.

Definition map_inputs {T U} (m : T -> U) (rho : inputs T) :=
  match rho with Inputs va vb vc vd ve vf vg vh =>
    Inputs (m va) (m vb) (m vc) (m vd) (m ve) (m vf) (m vg) (m vh) end.

Lemma fetch_map {T U} (m : T -> U) rho i :
  fetch (map_inputs m rho) i = m (fetch rho i).
Proof. destruct rho, i; reflexivity. Qed.

Inductive expr :=
| Literal (v : bool) | InputVar (i : slot) | Negate (x : expr)
| Conjoin (x y : expr) | Disjoin (x y : expr) | Branch (p x y : expr).

Fixpoint nodes (x : expr) :=
  match x with
  | Literal _ | InputVar _ => 1
  | Negate t => S (nodes t)
  | Conjoin l r | Disjoin l r => S (nodes l + nodes r)
  | Branch p l r => S (nodes p + nodes l + nodes r)
  end.

(* The exception parameter retains the identity and complete payload of a throw. *)
Inductive outcome (X : Type) := Value (v : bool) | Raised (error : X) | Diverges.
Arguments Value {X}.
Arguments Raised {X}.
Arguments Diverges {X}.

Definition demand {X} (o : outcome X) (k : bool -> outcome X) :=
  match o with Value v => k v | Raised err => Raised err | Diverges => Diverges end.

Fixpoint evaluate {X} (rho : inputs (outcome X)) (x : expr) : outcome X :=
  match x with
  | Literal v => Value v
  | InputVar i => fetch rho i
  | Negate t => demand (evaluate rho t) (fun v => Value (negb v))
  | Conjoin l r => demand (evaluate rho l) (fun v => if v then evaluate rho r else Value false)
  | Disjoin l r => demand (evaluate rho l) (fun v => if v then Value true else evaluate rho r)
  | Branch p l r => demand (evaluate rho p) (fun v => if v then evaluate rho l else evaluate rho r)
  end.

Inductive tree := Return (v : bool) | Ask (i : slot) (next : bool -> tree).

Fixpoint bind (t : tree) (k : bool -> tree) :=
  match t with Return v => k v | Ask i next => Ask i (fun v => bind (next v) k) end.

Fixpoint compile (x : expr) :=
  match x with
  | Literal v => Return v
  | InputVar i => Ask i Return
  | Negate t => bind (compile t) (fun v => Return (negb v))
  | Conjoin l r => bind (compile l) (fun v => if v then compile r else Return false)
  | Disjoin l r => bind (compile l) (fun v => if v then Return true else compile r)
  | Branch p l r => bind (compile p) (fun v => if v then compile l else compile r)
  end.

Fixpoint walk {X} (rho : inputs (outcome X)) (t : tree) :=
  match t with Return v => Value v | Ask i next => demand (fetch rho i) (fun v => walk rho (next v)) end.

Lemma walk_bind {X} (rho : inputs (outcome X)) t k :
  walk rho (bind t k) = demand (walk rho t) (fun v => walk rho (k v)).
Proof.
  induction t as [v | i next IH]; simpl; auto.
  destruct (fetch rho i); simpl; auto.
Qed.

Lemma compile_correct {X} (rho : inputs (outcome X)) x :
  walk rho (compile x) = evaluate rho x.
Proof.
  induction x; simpl; try reflexivity.
  - destruct (fetch rho i); reflexivity.
  - rewrite walk_bind, IHx. destruct (evaluate rho x); reflexivity.
  - rewrite walk_bind, IHx1. destruct (evaluate rho x1) as [[]| |]; simpl; auto.
  - rewrite walk_bind, IHx1. destruct (evaluate rho x1) as [[]| |]; simpl; auto.
  - rewrite walk_bind, IHx1. destruct (evaluate rho x1) as [[]| |]; simpl; auto.
Qed.

Fixpoint trace (rho : inputs bool) (seen : list slot) (t : tree) : list slot * bool :=
  match t with
  | Return v => ([], v)
  | Ask i next =>
    let k := next (fetch rho i) in
    if in_dec slot_eq i seen then trace rho seen k else
    let '(tail, v) := trace rho (i :: seen) k in (i :: tail, v)
  end.

Fixpoint first_demands (seen xs : list slot) :=
  match xs with [] => [] | i :: tail => if in_dec slot_eq i seen then first_demands seen tail
    else i :: first_demands (i :: seen) tail end.

Definition first_observation {R} seen (o : list slot * R) := (first_demands seen (fst o), snd o).

Definition remember_demand (seen : list slot) i := if in_dec slot_eq i seen then seen else i :: seen.

Lemma remembered_demands xs : forall seen,
  fold_left remember_demand xs seen = rev (first_demands seen xs) ++ seen.
Proof.
  induction xs as [|i tail IH]; intro seen; simpl; auto. rewrite IH. unfold remember_demand.
  destruct (in_dec slot_eq i seen); simpl; auto. now rewrite <- app_assoc.
Qed.

Definition reversed_trace {R} (o : list slot * R) := (rev (fst o), snd o).

Lemma remembered_first {R} (o : list slot * R) :
  accumulated remember_demand [] o = reversed_trace (first_observation [] o).
Proof. unfold accumulated, reversed_trace, first_observation; simpl. now rewrite remembered_demands, app_nil_r. Qed.

Fixpoint boolean_with {R} t (result : bool -> decision slot bool slot R) :=
  match t with
  | Return v => result v
  | Ask i next => Inspect [i] i (Bool.eqb true) (boolean_with (next true) result) (boolean_with (next false) result)
  end.

Definition boolean_decisions t := boolean_with t (fun v => Finish v).

Lemma boolean_with_bind {R} t k (result : bool -> decision slot bool slot R) :
  boolean_with (bind t k) result = boolean_with t (fun v => boolean_with (k v) result).
Proof. induction t as [v|i next IH]; simpl; auto. now rewrite !IH. Qed.

Lemma observe_boolean_with {R} values t (result : bool -> decision slot bool slot R) :
  observe values (boolean_with t result) =
  let '(ds,v) := observe values (boolean_decisions t) in prepend ds (observe values (result v)).
Proof.
  induction t as [v|i next IH]; cbn [boolean_decisions boolean_with observe].
  - unfold prepend. now destruct (observe _ _).
  - destruct (values i); cbn [Bool.eqb]; rewrite IH; unfold boolean_decisions;
      destruct (observe _ (boolean_with _ (fun v => Finish v))) as [ds v]; reflexivity.
Qed.

Lemma boolean_decisions_trace rho t : forall seen,
  first_observation seen (observe (fetch rho) (boolean_decisions t)) = trace rho seen t.
Proof.
  induction t as [v|i next IH]; intro seen; [reflexivity|].
  cbn [boolean_decisions boolean_with observe trace]. destruct (fetch rho i) eqn:answer; cbn [Bool.eqb];
    destruct (in_dec slot_eq i seen) as [known|fresh];
    rewrite <- IH; unfold boolean_decisions, first_observation, prepend; simpl;
    destruct (in_dec slot_eq i seen); try congruence;
    destruct (observe _ _) as [ds v]; reflexivity.
Qed.

Definition total {X} (o : outcome X) := match o with Value v => v | _ => false end.

Fixpoint replay {X} (rho : inputs (outcome X)) (ds : list slot) (v : bool) :=
  match ds with [] => Value v | i :: tail => demand (fetch rho i) (fun _ => replay rho tail v) end.

Lemma replay_trace {X} (rho : inputs (outcome X)) t seen :
  (forall i, In i seen -> exists v, fetch rho i = Value v) ->
  let '(ds, v) := trace (map_inputs total rho) seen t in replay rho ds v = walk rho t.
Proof.
  revert seen. induction t as [v | i next IH]; intros seen known; simpl; auto.
  rewrite fetch_map. destruct (in_dec slot_eq i seen) as [already | fresh].
  - destruct (known i already) as [v found]. rewrite found. apply IH. exact known.
  - destruct (fetch rho i) as [v|err|] eqn:found; simpl.
    + specialize (IH v (i :: seen)). destruct (trace _ _ (next v)) as [ds result].
      simpl. rewrite found. apply IH. intros j [same | old].
      * subst. now exists v.
      * now apply known.
    + destruct (trace _ _ (next false)); simpl. now rewrite found.
    + destruct (trace _ _ (next false)); simpl. now rewrite found.
Qed.

Definition same_result {R} (equal : R -> R -> bool) (x y : list slot * R) :=
  if list_eq_dec slot_eq (fst x) (fst y) then equal (snd x) (snd y) else false.

Lemma same_result_spec {R} (equal : R -> R -> bool) (correct : forall a b, equal a b = true <-> a = b) x y :
  same_result equal x y = true <-> x = y.
Proof.
  destruct x as [xs v], y as [ys w]. unfold same_result; simpl.
  destruct (list_eq_dec slot_eq xs ys); [subst; rewrite correct|]; split; intro E; congruence.
Qed.

Lemma same_reversed {R} (equal : R -> R -> bool) x y :
  same_result equal (reversed_trace x) (reversed_trace y) = same_result equal x y.
Proof.
  destruct x as [xs v], y as [ys w]. unfold same_result, reversed_trace; simpl.
  destruct (list_eq_dec slot_eq (rev xs) (rev ys)) as [same|different], (list_eq_dec slot_eq xs ys);
    subst; try congruence. apply (f_equal (@rev slot)) in same. now rewrite !rev_involutive in same.
Qed.

Definition same := same_result Bool.eqb.

Lemma same_sound x y : same x y = true -> x = y.
Proof.
  apply (same_result_spec _ Bool.eqb_true_iff).
Qed.

Definition both (k : bool -> bool) := k false && k true.
Lemma both_sound k v : both k = true -> k v = true.
Proof. unfold both. rewrite andb_true_iff. destruct v; tauto. Qed.

Definition assignments (k : inputs bool -> bool) :=
  both (fun va => both (fun vb => both (fun vc => both (fun vd =>
  both (fun ve => both (fun vf => both (fun vg => both (fun vh =>
    k (Inputs va vb vc vd ve vf vg vh))))))))).

Lemma assignments_sound k rho : assignments k = true -> k rho = true.
Proof.
  destruct rho as [va vb vc vd ve vf vg vh]. unfold assignments.
  intro good. do 8 (eapply both_sound in good; cbn beta in good).
  exact good.
Qed.

Lemma assignments_complete k : (forall rho, k rho = true) -> assignments k = true.
Proof.
  intro all. assert (both_complete : forall f, (forall v, f v = true) -> both f = true).
  { intros f yes. unfold both. now rewrite !yes. }
  unfold assignments. do 8 (apply both_complete; intro). apply all.
Qed.

Definition boolean_paths {R} (equal : R -> R -> bool) (l r : decision slot bool slot R) :=
  compare_paths slot_eq remember_demand (fun _ => [false;true]) [] (same_result equal) l r.

Lemma boolean_paths_spec {R} (equal : R -> R -> bool) (correct : forall x y, equal x y = true <-> x = y) l r :
  boolean_paths equal l r = true <->
    forall values, first_observation [] (observe values l) = first_observation [] (observe values r).
Proof.
  unfold boolean_paths. rewrite (compare_paths_spec slot_eq remember_demand false) by discriminate.
  setoid_rewrite remembered_first. setoid_rewrite same_reversed.
  setoid_rewrite (same_result_spec _ correct). split; intros checked values; auto.
  apply checked. intro i. destruct (values i); simpl; tauto.
Qed.

Definition boolean_search l r :=
  boolean_paths Bool.eqb (boolean_decisions (compile l)) (boolean_decisions (compile r)).

Theorem boolean_search_decision l r : boolean_search l r =
  assignments (fun rho => same (trace rho [] (compile l)) (trace rho [] (compile r))).
Proof.
  apply eq_true_iff_eq. unfold boolean_search, boolean_paths. rewrite (compare_paths_spec slot_eq remember_demand false) by discriminate.
  setoid_rewrite remembered_first. setoid_rewrite same_reversed.
  split.
  - intro checked. apply assignments_complete. intro rho. rewrite <- !boolean_decisions_trace.
    apply checked. intro i. destruct (fetch rho i); simpl; tauto.
  - intros checked values _. pose (rho := Inputs (values A) (values B) (values C) (values D)
      (values E) (values F) (values G) (values H)).
    assert (agree : forall i, values i = fetch rho i) by (destruct i; reflexivity).
    rewrite !(observe_ext values (fetch rho) _ agree), !boolean_decisions_trace.
    exact (assignments_sound _ rho checked).
Qed.

Definition within_node_limit count := count <=? 64.

Definition equivalent (l r : expr) :=
  within_node_limit (nodes l) && within_node_limit (nodes r) &&
  boolean_search l r.

Theorem equivalent_sound l r :
  equivalent l r = true -> forall X (rho : inputs (outcome X)), evaluate rho l = evaluate rho r.
Proof.
  unfold equivalent. rewrite boolean_search_decision, andb_true_iff. intros [_ checked] X rho.
  pose proof (assignments_sound _ (map_inputs total rho) checked) as traces.
  apply same_sound in traces.
  assert (empty : forall i : slot, In i [] -> exists v, fetch rho i = Value v) by contradiction.
  pose proof (replay_trace rho (compile l) [] empty) as left.
  pose proof (replay_trace rho (compile r) [] empty) as right.
  rewrite traces in left. destruct (trace _ _ (compile r)).
  rewrite <- !compile_correct. congruence.
Qed.

Inductive plan (Id : Type) :=
| SkipSuites (proven : list Id)
| RunBaselines (proven : list Id) (first : Id) (remaining : list Id).
Arguments SkipSuites {Id}.
Arguments RunBaselines {Id}.

Section Campaign.
Context {Id : Type} (certified : Id -> bool).

Definition schedule (selected : list Id) :=
  let '(proven, measured) := partition certified selected in
  match measured with
  | [] => SkipSuites proven
  | first :: remaining => RunBaselines proven first remaining
  end.

Definition groups (requests : plan Id) :=
  match requests with
  | SkipSuites proven => (proven, [])
  | RunBaselines proven first rest => (proven, first :: rest)
  end.

Lemma scheduled_groups selected :
  groups (schedule selected) = partition certified selected.
Proof. unfold schedule. destruct (partition _ _) as [proven [|first rest]]; reflexivity. Qed.

Theorem classified_selection selected id :
  let '(proven, measured) := groups (schedule selected) in
  (In id proven <-> In id selected /\ certified id = true) /\
  (In id measured <-> In id selected /\ certified id = false).
Proof.
  rewrite scheduled_groups, partition_as_filter. cbn zeta.
  rewrite !filter_In, negb_true_iff. tauto.
Qed.

Lemma partition_permutation selected :
  let '(proven, measured) := partition certified selected in
  Permutation selected (proven ++ measured).
Proof.
  induction selected as [|id rest IH]; cbn; [constructor|].
  destruct (partition certified rest) as [proven measured].
  destruct (certified id); cbn.
  - now apply perm_skip.
  - eapply perm_trans; [now apply perm_skip, IH | apply Permutation_middle].
Qed.

Theorem classified_once selected :
  NoDup selected ->
  let '(proven, measured) := groups (schedule selected) in
  NoDup (proven ++ measured).
Proof.
  rewrite scheduled_groups. pose proof (partition_permutation selected) as perm.
  destruct (partition certified selected). now apply Permutation_NoDup.
Qed.

Theorem no_measurements_skip_suites selected :
  snd (groups (schedule selected)) = [] ->
  schedule selected = SkipSuites (fst (groups (schedule selected))).
Proof. destruct (schedule selected); cbn; congruence. Qed.

Theorem skip_suites_iff_all_proven selected :
  schedule selected = SkipSuites selected <->
  Forall (fun id => certified id = true) selected.
Proof.
  split.
  - intros skipped. apply Forall_forall. intros id member.
    pose proof (classified_selection selected id) as classified.
    rewrite skipped in classified. cbn [groups] in classified. tauto.
  - intros checked.
    assert (partitioned : partition certified selected = (selected, [])).
    { induction checked as [|id rest approved _ IH]; [reflexivity|].
      change (certified id = true) in approved. cbn [partition]. now rewrite IH, approved. }
    unfold schedule. now rewrite partitioned.
Qed.
End Campaign.

(* The compiler numbers each insertion independently of proof collection. *)
Definition exact_positions (count : nat) (positions : list nat) :=
  negb (count =? 0) && (length positions =? count) &&
  if list_eq_dec Nat.eq_dec positions (seq 1 (length positions)) then true else false.

Theorem exact_positions_spec count positions :
  exact_positions count positions = true <-> count <> 0 /\ positions = seq 1 count.
Proof.
  unfold exact_positions. rewrite !andb_true_iff, negb_true_iff, Nat.eqb_neq, Nat.eqb_eq.
  split.
  - intros [[positive len] checked]. rewrite len in checked.
    destruct (list_eq_dec _ _ _); intuition discriminate.
  - intros [positive ->]. rewrite length_seq.
    destruct (list_eq_dec _ _ _); intuition.
Qed.

Theorem each_position_once count positions :
  exact_positions count positions = true ->
  NoDup positions /\ forall p, In p positions <-> 1 <= p < 1 + count.
Proof.
  rewrite exact_positions_spec. intros [_ ->]. split.
  - apply seq_NoDup.
  - intro p. apply in_seq.
Qed.
