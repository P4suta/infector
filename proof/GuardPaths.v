From Stdlib Require Import List Bool ZArith Lia Ring.
Require Import BooleanEquivalence IntegerEquivalence.
Import ListNotations.
Open Scope Z_scope.

Theorem opposite_machine_offset modulus x literal opposite :
  modulus <> 0 -> opposite mod modulus = (- literal) mod modulus ->
  (x + opposite) mod modulus = (x - literal) mod modulus /\
  (x - opposite) mod modulus = (x + literal) mod modulus.
Proof.
  intros nonzero congruent. split.
  - replace (x - literal) with (x + - literal) by ring.
    now rewrite (Z.add_mod x opposite modulus nonzero),
      (Z.add_mod x (- literal) modulus nonzero), congruent.
  - replace (x + literal) with (x - - literal) by ring.
    now rewrite (Zminus_mod x opposite modulus),
      (Zminus_mod x (- literal) modulus), congruent.
Qed.

Inductive scalar := Bound (i : slot) | Whole (n : Z)
  | Add (l r : scalar) | Sub (l r : scalar).

Fixpoint scalar_value (rho : slot -> Z) e :=
  match e with Bound i => rho i | Whole n => n
  | Add l r => scalar_value rho l + scalar_value rho r
  | Sub l r => scalar_value rho l - scalar_value rho r end.

Fixpoint demands e := match e with
  | Bound i => [i] | Whole _ => [] | Add l r | Sub l r => demands l ++ demands r end.

Definition slots := [A;B;C;D;E;F;G;H].
Definition form := (Z * list (slot * Z))%type.
Definition normal e : form :=
  (scalar_value (fun _ => 0) e,
   map (fun i => (i, scalar_value (fun j => if slot_eq i j then 1 else 0) e -
                      scalar_value (fun _ => 0) e)) slots).

Definition linear (rho : slot -> Z) (f : form) :=
  fst f + fold_right (fun p acc => snd p * rho (fst p) + acc) 0 (snd f).

Lemma normal_correct rho e : linear rho (normal e) = scalar_value rho e.
Proof.
  unfold linear, normal, slots; cbn [map fold_right fst snd].
  induction e as [i|n|l IH r JH|l IH r JH]; cbn [scalar_value] in *.
  - destruct i; repeat match goal with |- context [slot_eq ?x ?y] => destruct (slot_eq x y); try congruence end; ring.
  - ring.
  - rewrite <- IH, <- JH; ring.
  - rewrite <- IH, <- JH; ring.
Qed.

Definition form_eq (x y : form) : {x=y}+{x<>y}.
Proof. decide equality; [apply list_eq_dec; decide equality; [apply Z.eq_dec|apply slot_eq]|apply Z.eq_dec]. Defined.

Definition divisor (cs : list (slot * Z)) := fold_right (fun p g => Z.gcd (snd p) g) 0 cs.

Lemma divides_sum g rho (cs : list (slot * Z)) :
  (g | divisor cs) ->
  (g | fold_right (fun p acc => snd p * rho (fst p) + acc) 0 cs).
Proof.
  induction cs as [|[i c] tail IH]; cbn; auto. intros H.
  apply Z.divide_add_r.
  - apply Z.divide_mul_l. eapply Z.divide_trans; [exact H|apply Z.gcd_divide_l].
  - apply IH. eapply Z.divide_trans; [exact H|apply Z.gcd_divide_r].
Qed.

Definition zero_possible (f : form) :=
  let g := divisor (snd f) in
  if Z.eqb g 0 then Z.eqb (fst f) 0 else Z.eqb (fst f mod g) 0.

Lemma actual_zero rho f : linear rho f = 0 -> zero_possible f = true.
Proof.
  destruct f as [c cs]. unfold linear, zero_possible; cbn [fst snd].
  set (g := divisor cs). pose proof (divides_sum g rho cs (Z.divide_refl g)) as D.
  destruct D as [k K]. intros zero. destruct (Z.eqb_spec g 0) as [->|nz].
  - apply Z.eqb_eq. lia.
  - apply Z.eqb_eq, Z.mod_divide; auto. exists (-k); nia.
Qed.

Inductive relation_kind := Below | Through | Above | From | EqualTo | Different.
Definition matches op c :=
  match op, c with
  | Below,Lt | Through,Lt | Through,Eq | Above,Gt | From,Gt | From,Eq
  | EqualTo,Eq | Different,Lt | Different,Gt => true | _,_ => false end.

Inductive predicate := Truth (v : bool) | Relation (op : relation_kind) (l r : scalar)
 | Complement (p : predicate) | BothOf (l r : predicate) | EitherOf (l r : predicate).
Inductive path := Destination (label : nat) | Guard (p : predicate) (yes no : path).

Definition tested l r := normal (Sub l r).
Fixpoint predicate_keys p := match p with
  | Truth _ => [] | Relation _ l r => [tested l r] | Complement q => predicate_keys q
  | BothOf l r | EitherOf l r => predicate_keys l ++ predicate_keys r end.
Fixpoint path_keys t := match t with Destination _ => []
  | Guard p yes no => predicate_keys p ++ path_keys yes ++ path_keys no end.

Fixpoint test_trace (order : form -> comparison) p : list slot * bool :=
  match p with
  | Truth v => ([],v)
  | Relation op l r => (demands l ++ demands r, matches op (order (tested l r)))
  | Complement q => let '(ds,v) := test_trace order q in (ds, negb v)
  | BothOf l r => let '(ds,v) := test_trace order l in if v then
      let '(more,w) := test_trace order r in (ds ++ more,w) else (ds,false)
  | EitherOf l r => let '(ds,v) := test_trace order l in if v then (ds,true)
      else let '(more,w) := test_trace order r in (ds ++ more,w)
  end.
Fixpoint path_trace order t : list slot * nat :=
  match t with Destination n => ([],n)
  | Guard p yes no => let '(ds,v) := test_trace order p in
      let '(more,n) := if v then path_trace order yes else path_trace order no in
      (ds ++ more,n) end.

Lemma test_ext f g p : (forall k, In k (predicate_keys p) -> f k = g k) ->
  test_trace f p = test_trace g p.
Proof.
  induction p; simpl; intro same; auto.
  - rewrite same; simpl; auto.
  - rewrite IHp; auto.
  - rewrite IHp1, IHp2; auto using in_or_app.
  - rewrite IHp1, IHp2; auto using in_or_app.
Qed.

Lemma path_ext f g t : (forall k, In k (path_keys t) -> f k = g k) ->
  path_trace f t = path_trace g t.
Proof.
  induction t; simpl; intro same; auto.
  rewrite (test_ext f g p), IHt1, IHt2; try reflexivity;
    intros k member; apply same; rewrite !in_app_iff; tauto.
Qed.

Fixpoint first_demands (seen xs : list slot) :=
  match xs with [] => [] | i :: tail => if in_dec slot_eq i seen then first_demands seen tail
    else i :: first_demands (i :: seen) tail end.

Fixpoint force {X R} (rho : slot -> partial X Z) (xs : list slot) (result : R) : partial X R :=
  match xs with [] => Gives result | i :: tail =>
    match rho i with Gives _ => force rho tail result | Fails e => Fails e | Spins => Spins end end.

Lemma force_first {X R} (rho : slot -> partial X Z) (v : R) xs seen :
  (forall i, In i seen -> exists n, rho i = Gives n) ->
  force rho (first_demands seen xs) v = force rho xs v.
Proof.
  revert seen. induction xs as [|i tail IH]; simpl; auto. intros seen known.
  destruct (in_dec slot_eq i seen) as [old|fresh].
  - destruct (known i old) as [n ->]. now apply IH.
  - simpl. destruct (rho i) as [n|e|] eqn:got; auto.
    apply IH. intros j [->|prev]; eauto.
Qed.

Definition valuation {X} (rho : slot -> partial X Z) i := match rho i with Gives n => n | _ => 0 end.
Definition actual rho f := Z.compare (linear rho f) 0.
Definition observe_path {X R} (rho : slot -> partial X Z) (leaf : nat -> R) t :=
  let '(ds,n) := path_trace (actual (valuation rho)) t in force rho ds (leaf n).

Fixpoint lookup_order (env : list (form * comparison)) k :=
  match env with [] => Eq | (j,c) :: rest => if form_eq k j then c else lookup_order rest k end.

Fixpoint all_orders (keys : list form) (check : list (form * comparison) -> bool) :=
  match keys with [] => check []
  | k :: rest => all_orders rest (fun env =>
      check ((k,Lt)::env) && check ((k,Gt)::env) &&
      (negb (zero_possible k) || check ((k,Eq)::env))) end.

Lemma all_actual keys check rho : all_orders keys check = true ->
  check (map (fun k => (k,actual rho k)) keys) = true.
Proof.
  revert check. induction keys as [|k rest IH]; simpl; auto. intros check good.
  apply IH in good. rewrite !andb_true_iff in good.
  destruct good as [[lt gt] eq]. unfold actual at 1.
  destruct (Z.compare_spec (linear rho k) 0); auto.
  rewrite (actual_zero rho k H) in eq. exact eq.
Qed.

Lemma lookup_actual rho keys k : In k keys ->
  lookup_order (map (fun j => (j,actual rho j)) keys) k = actual rho k.
Proof.
  induction keys; simpl; intros H; [contradiction|].
  destruct (form_eq k a); subst; auto. destruct H; congruence || auto.
Qed.

Definition agrees_on_path l r env :=
  let '(xs,i) := path_trace (lookup_order env) l in
  let '(ys,j) := path_trace (lookup_order env) r in
  if list_eq_dec slot_eq (first_demands [] xs) (first_demands [] ys) then Nat.eqb i j else false.

Definition complement_relation op := match op with
  | Below => From | Through => Above | Above => Through | From => Below
  | EqualTo => Different | Different => EqualTo end.

Fixpoint normalize_test (negated : bool) p := match p with
  | Truth b => Truth (if negated then negb b else b)
  | Relation op l r => Relation (if negated then complement_relation op else op) l r
  | Complement q => normalize_test (negb negated) q
  | BothOf l r => if negated then EitherOf (normalize_test true l) (normalize_test true r)
      else BothOf (normalize_test false l) (normalize_test false r)
  | EitherOf l r => if negated then BothOf (normalize_test true l) (normalize_test true r)
      else EitherOf (normalize_test false l) (normalize_test false r) end.

Lemma normalize_test_trace order p : forall negated,
  test_trace order (normalize_test negated p) =
  let '(ds,b) := test_trace order p in (ds, if negated then negb b else b).
Proof.
  induction p as [b|op l r|q IH|l IH r JH|l IH r JH]; intros negated.
  - now destruct negated.
  - destruct negated, op, (order (tested l r)) eqn:observed; simpl; now rewrite ?observed.
  - simpl. rewrite IH. destruct (test_trace order q) as [ds []], negated; reflexivity.
  - destruct negated; simpl; rewrite IH; destruct (test_trace order l) as [ds []];
      simpl; rewrite ?JH; destruct (test_trace order r) as [more []]; reflexivity.
  - destruct negated; simpl; rewrite IH; destruct (test_trace order l) as [ds []];
      simpl; rewrite ?JH; destruct (test_trace order r) as [more []]; reflexivity.
Qed.

Fixpoint normalize_path t := match t with
  | Destination n => Destination n
  | Guard p yes no => Guard (normalize_test false p) (normalize_path yes) (normalize_path no) end.

Lemma normalize_path_trace order t : path_trace order (normalize_path t) = path_trace order t.
Proof.
  induction t; simpl; auto. rewrite normalize_test_trace.
  destruct (test_trace order p) as [ds []]; simpl; now rewrite ?IHt1, ?IHt2.
Qed.

Definition scalar_eq (x y : scalar) : {x=y}+{x<>y}.
Proof. decide equality; auto using slot_eq, Z.eq_dec. Defined.
Definition predicate_eq (x y : predicate) : {x=y}+{x<>y}.
Proof. decide equality; auto using scalar_eq, Bool.bool_dec; decide equality. Defined.
Definition label_eq (x y : nat) : {x=y}+{x<>y}.
Proof. destruct (Nat.eqb x y) eqn:E; [left; now apply Nat.eqb_eq|right; now apply Nat.eqb_neq]. Defined.
Definition path_eq (x y : path) : {x=y}+{x<>y}.
Proof. decide equality; auto using predicate_eq, label_eq. Defined.

Definition guarded_equivalent l r :=
  if path_eq (normalize_path l) (normalize_path r) then true else
  all_orders (nodup form_eq (path_keys l ++ path_keys r)) (agrees_on_path l r).

Lemma all_orders_true keys : forall check, (forall env, check env = true) ->
  all_orders keys check = true.
Proof.
  induction keys as [|k keys IH]; simpl; intros check verified; auto.
  apply IH. intro env. now rewrite !verified, Bool.orb_true_r.
Qed.

Theorem guarded_normalization_decision l r : guarded_equivalent l r =
  all_orders (nodup form_eq (path_keys l ++ path_keys r)) (agrees_on_path l r).
Proof.
  unfold guarded_equivalent. destruct (path_eq (normalize_path l) (normalize_path r)) as [same|]; auto.
  symmetry. apply all_orders_true. intro env. unfold agrees_on_path.
  rewrite <- (normalize_path_trace _ l), <- (normalize_path_trace _ r), same.
  destruct (path_trace _ (normalize_path r)) as [ds label].
  destruct (list_eq_dec slot_eq (first_demands [] ds) (first_demands [] ds)); try congruence.
  apply Nat.eqb_refl.
Qed.

Theorem guarded_equivalent_sound l r : guarded_equivalent l r = true ->
  forall X R (rho : slot -> partial X Z) (leaf : nat -> R),
  observe_path rho leaf l = observe_path rho leaf r.
Proof.
  intros good X R rho leaf. rewrite guarded_normalization_decision in good.
  set (keys := nodup form_eq (path_keys l ++ path_keys r)) in *.
  apply (all_actual _ _ (valuation rho)) in good.
  unfold agrees_on_path in good.
  assert (known : forall k, In k (path_keys l ++ path_keys r) ->
    lookup_order (map (fun j => (j,actual (valuation rho) j)) keys) k = actual (valuation rho) k).
  { intros. apply lookup_actual. unfold keys. now apply nodup_In. }
  rewrite (path_ext _ (actual (valuation rho)) l), (path_ext _ (actual (valuation rho)) r) in good
    by auto using in_or_app.
  unfold observe_path. destruct (path_trace _ l) as [xs i], (path_trace _ r) as [ys j].
  destruct (list_eq_dec _ _ _) as [ds|]; try discriminate.
  apply Nat.eqb_eq in good; subst. rewrite <- (force_first rho (leaf j) xs []),
    <- (force_first rho (leaf j) ys []); simpl; congruence || tauto.
Qed.

Definition scalar_equivalent l r :=
  if form_eq (normal l) (normal r) then
  if list_eq_dec slot_eq (first_demands [] (demands l)) (first_demands [] (demands r))
  then true else false else false.

Definition observe_scalar {X} (rho : slot -> partial X Z) t :=
  force rho (demands t) (scalar_value (valuation rho) t).

Theorem scalar_equivalent_sound l r : scalar_equivalent l r = true ->
  forall X (rho : slot -> partial X Z), observe_scalar rho l = observe_scalar rho r.
Proof.
  unfold scalar_equivalent. destruct (form_eq _ _) as [same|]; try discriminate.
  destruct (list_eq_dec _ _ _) as [ds|]; try discriminate.
  intros _ X rho. unfold observe_scalar. rewrite <- !normal_correct, same.
  rewrite <- (force_first rho _ (demands l) []), <- (force_first rho _ (demands r) []);
    simpl; congruence || tauto.
Qed.

(* Relate the demand trace to a strict arithmetic evaluator and lazy control flow. *)
Definition bind_partial {X A B} (p : partial X A) (k : A -> partial X B) :=
  match p with Gives n => k n | Fails e => Fails e | Spins => Spins end.

Fixpoint prefix {X A} (rho : slot -> partial X Z) xs (result : partial X A) :=
  match xs with [] => result | i :: tail =>
    bind_partial (rho i) (fun _ => prefix rho tail result) end.

Lemma force_prefix {X A} (rho : slot -> partial X Z) xs (v : A) :
  force rho xs v = prefix rho xs (Gives v).
Proof. induction xs; simpl; auto. destruct (rho a); auto. Qed.

Lemma prefix_app {X A} (rho : slot -> partial X Z) xs ys (v : partial X A) :
  prefix rho (xs ++ ys) v = prefix rho xs (prefix rho ys v).
Proof. induction xs; simpl; auto. destruct (rho a); auto. Qed.

Lemma bind_prefix {X A B} (rho : slot -> partial X Z) xs (v : partial X A) (k : A -> partial X B) :
  bind_partial (prefix rho xs v) k = prefix rho xs (bind_partial v k).
Proof. induction xs; simpl; auto. destruct (rho a); auto. Qed.

Fixpoint run_scalar {X} (rho : slot -> partial X Z) s : partial X Z :=
  match s with
  | Bound i => rho i | Whole n => Gives n
  | Add l r => bind_partial (run_scalar rho l) (fun x =>
      bind_partial (run_scalar rho r) (fun y => Gives (x+y)))
  | Sub l r => bind_partial (run_scalar rho l) (fun x =>
      bind_partial (run_scalar rho r) (fun y => Gives (x-y))) end.

Lemma run_scalar_trace {X} (rho : slot -> partial X Z) s :
  run_scalar rho s = prefix rho (demands s) (Gives (scalar_value (valuation rho) s)).
Proof.
  induction s; simpl.
  - unfold valuation. destruct (rho i); reflexivity.
  - reflexivity.
  - rewrite IHs1, IHs2, !bind_prefix. simpl. rewrite bind_prefix, prefix_app. reflexivity.
  - rewrite IHs1, IHs2, !bind_prefix. simpl. rewrite bind_prefix, prefix_app. reflexivity.
Qed.

Fixpoint run_test {X} (rho : slot -> partial X Z) p : partial X bool :=
  match p with
  | Truth b => Gives b
  | Relation op l r => bind_partial (run_scalar rho l) (fun x =>
      bind_partial (run_scalar rho r) (fun y => Gives (matches op (Z.compare x y))))
  | Complement q => bind_partial (run_test rho q) (fun b => Gives (negb b))
  | BothOf l r => bind_partial (run_test rho l) (fun b => if b then run_test rho r else Gives false)
  | EitherOf l r => bind_partial (run_test rho l) (fun b => if b then Gives true else run_test rho r)
  end.

Lemma test_trace_correct {X} (rho : slot -> partial X Z) p :
  run_test rho p = let '(xs,b) := test_trace (actual (valuation rho)) p in prefix rho xs (Gives b).
Proof.
  induction p; cbn [run_test test_trace]; try reflexivity.
  - rewrite !run_scalar_trace, bind_prefix; simpl; rewrite bind_prefix, prefix_app.
    unfold actual, tested. rewrite normal_correct. cbn [scalar_value].
    assert (forall x y : Z, (x-y ?= 0) = (x ?= y)).
    { intros x y. destruct (Z.compare_spec x y), (Z.compare_spec (x-y) 0); congruence || lia. }
    now rewrite H.
  - rewrite IHp. destruct (test_trace _ p) as [xs b]. now rewrite bind_prefix.
  - rewrite IHp1, IHp2. destruct (test_trace _ p1) as [xs []], (test_trace _ p2) as [ys b];
      rewrite bind_prefix; simpl; auto using eq_sym, prefix_app.
  - rewrite IHp1, IHp2. destruct (test_trace _ p1) as [xs []], (test_trace _ p2) as [ys b];
      rewrite bind_prefix; simpl; auto using eq_sym, prefix_app.
Qed.

Fixpoint run_path {X R} (rho : slot -> partial X Z) (leaf : nat -> partial X R) t :=
  match t with Destination n => leaf n | Guard p yes no =>
    bind_partial (run_test rho p) (fun b => if b then run_path rho leaf yes else run_path rho leaf no) end.

Lemma run_path_trace {X R} (rho : slot -> partial X Z) (leaf : nat -> partial X R) t :
  run_path rho leaf t = let '(xs,n) := path_trace (actual (valuation rho)) t in prefix rho xs (leaf n).
Proof.
  induction t; cbn [run_path path_trace]; auto.
  rewrite test_trace_correct. destruct (test_trace _ p) as [xs []]; rewrite bind_prefix; simpl.
  - rewrite IHt1. destruct (path_trace _ t1); now rewrite prefix_app.
  - rewrite IHt2. destruct (path_trace _ t2); now rewrite prefix_app.
Qed.

Theorem guarded_programs_agree l r : guarded_equivalent l r = true ->
  forall X R (rho : slot -> partial X Z) (leaf : nat -> partial X R),
  run_path rho leaf l = run_path rho leaf r.
Proof.
  intros good X R rho leaf.
  pose proof (guarded_equivalent_sound _ _ good X (partial X R) rho leaf) as same.
  unfold observe_path in same. rewrite !run_path_trace.
  destruct (path_trace _ l) as [xs i], (path_trace _ r) as [ys j].
  rewrite !force_prefix in same.
  apply (f_equal (fun x => bind_partial x (fun v => v))) in same.
  now rewrite !bind_prefix in same.
Qed.

Theorem scalar_programs_agree l r : scalar_equivalent l r = true ->
  forall X (rho : slot -> partial X Z), run_scalar rho l = run_scalar rho r.
Proof.
  intro good; intros. pose proof (scalar_equivalent_sound _ _ good X rho) as same.
  unfold observe_scalar in same. rewrite !force_prefix in same. now rewrite !run_scalar_trace.
Qed.
