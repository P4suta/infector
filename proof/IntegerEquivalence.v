From Stdlib Require Import ZArith Bool Lia Ring.
Open Scope Z_scope.

Inductive number := Argument | Constant (n : Z) | Plus (l r : number) | Minus (l r : number).
Inductive boundary := Less | AtMost | Greater | AtLeast.
Inductive calculation := Quantity (n : number) | Compare (op : boundary) (l r : number).
Inductive partial (X A : Type) := Gives (value : A) | Fails (error : X) | Spins.
Arguments Gives {X A}. Arguments Fails {X A}. Arguments Spins {X A}.

Definition map_value {X A B} (f : A -> B) (v : partial X A) : partial X B :=
  match v with Gives n => Gives (f n) | Fails e => Fails e | Spins => Spins end.

Definition strict2 {X A B} (f : A -> A -> B) (l r : partial X A) : partial X B :=
  match l with Gives v => map_value (f v) r | Fails e => Fails e | Spins => Spins end.

Fixpoint interpret {X} (x : partial X Z) (e : number) :=
  match e with Argument => x | Constant n => Gives n
  | Plus l r => strict2 Z.add (interpret x l) (interpret x r)
  | Minus l r => strict2 Z.sub (interpret x l) (interpret x r) end.

Record line := Line { slope : Z; offset : Z; demanded : bool }.

Definition combine (op : Z -> Z -> Z) l r :=
  Line (op (slope l) (slope r)) (op (offset l) (offset r)) (demanded l || demanded r).

Fixpoint normalize (e : number) :=
  match e with Argument => Line 1 0 true | Constant n => Line 0 n false
  | Plus l r => combine Z.add (normalize l) (normalize r)
  | Minus l r => combine Z.sub (normalize l) (normalize r) end.

Definition apply_line {X} (x : partial X Z) l : partial X Z :=
  match x with
  | Gives n => Gives (slope l * n + offset l)
  | Fails err => if demanded l then Fails err else Gives (offset l)
  | Spins => if demanded l then Spins else Gives (offset l) end.

Lemma normalize_sound {X} (x : partial X Z) e :
  interpret x e = apply_line x (normalize e).
Proof.
  induction e as [|n|l IH r JH|l IH r JH].
  - destruct x; cbn [interpret normalize apply_line slope offset demanded]; try reflexivity.
    f_equal; ring.
  - destruct x; cbn [interpret normalize apply_line slope offset demanded]; try reflexivity.
  - cbn [interpret normalize]. rewrite IH, JH.
    destruct (normalize l) as [a b []], (normalize r) as [c d []], x;
      cbn [strict2 map_value apply_line combine slope offset demanded orb]; try reflexivity; f_equal; ring.
  - cbn [interpret normalize]. rewrite IH, JH.
    destruct (normalize l) as [a b []], (normalize r) as [c d []], x;
      cbn [strict2 map_value apply_line combine slope offset demanded orb]; try reflexivity; f_equal; ring.
Qed.

Definition line_eq l r :=
  Z.eqb (slope l) (slope r) && Z.eqb (offset l) (offset r) && Bool.eqb (demanded l) (demanded r).

Lemma line_eq_sound l r : line_eq l r = true -> l = r.
Proof.
  destruct l as [a b u], r as [c d v]. unfold line_eq; cbn.
  rewrite !andb_true_iff, !Z.eqb_eq, Bool.eqb_true_iff. intros [[-> ->] ->]. reflexivity.
Qed.

Definition no_integer_zero l :=
  if Z.eqb (slope l) 0 then negb (Z.eqb (offset l) 0)
  else negb (Z.eqb (offset l mod slope l) 0).

Lemma no_integer_zero_sound l : no_integer_zero l = true ->
  forall x, slope l * x + offset l <> 0.
Proof.
  destruct l as [a b used]; unfold no_integer_zero; cbn.
  destruct (Z.eqb_spec a 0) as [->|nonzero]; rewrite negb_true_iff, Z.eqb_neq.
  - intros; lia.
  - intros indivisible x root. apply indivisible, Z.mod_divide; auto.
    exists (-x); nia.
Qed.

Definition difference op l r :=
  match op with Less | AtMost => Minus r l | Greater | AtLeast => Minus l r end.
Definition inclusive op := match op with AtMost | AtLeast => true | _ => false end.
Definition accepts include n := if include : bool then Z.leb 0 n else Z.ltb 0 n.
Definition relation op := match op with
  | Less => Z.ltb | AtMost => Z.leb | Greater => fun a b => Z.ltb b a | AtLeast => fun a b => Z.leb b a end.

Lemma relation_difference {X} (x : partial X Z) op l r :
  strict2 (relation op) (interpret x l) (interpret x r) =
  map_value (accepts (inclusive op)) (apply_line x (normalize (difference op l r))).
Proof.
  rewrite !normalize_sound. destruct op;
    cbn [difference normalize]; destruct (normalize l) as [a b []], (normalize r) as [c d []], x;
    cbn [apply_line combine slope offset demanded strict2 map_value relation inclusive accepts orb];
    try reflexivity; f_equal; apply eq_true_iff_eq; rewrite ?Z.leb_le, ?Z.ltb_lt; lia.
Qed.

Definition compare_lines op l r op' l' r' :=
  let first := normalize (difference op l r) in
  let second := normalize (difference op' l' r') in
  line_eq first second && (Bool.eqb (inclusive op) (inclusive op') || no_integer_zero first).

Lemma off_boundary i j v : v <> 0 -> accepts i v = accepts j v.
Proof.
  destruct i, j; cbn; try reflexivity; intros nz; apply eq_true_iff_eq;
    rewrite ?Z.leb_le, ?Z.ltb_lt; lia.
Qed.

Lemma compare_lines_sound {X} (x : partial X Z) op l r op' l' r' :
  compare_lines op l r op' l' r' = true ->
  strict2 (relation op) (interpret x l) (interpret x r) =
  strict2 (relation op') (interpret x l') (interpret x r').
Proof.
  unfold compare_lines. rewrite andb_true_iff, orb_true_iff, !relation_difference.
  intros [same [both | never]].
  - apply line_eq_sound in same. rewrite Bool.eqb_true_iff in both. now rewrite same, both.
  - apply line_eq_sound in same. rewrite <- same.
    pose proof (no_integer_zero_sound _ never) as nz.
    destruct (normalize (difference op l r)) as [a b used]; cbn in nz.
    pose proof (nz 0) as zero.
    destruct x, used; cbn [apply_line map_value slope offset demanded]; try reflexivity;
      f_equal; apply off_boundary; auto; lia.
Qed.

Definition integer_equivalent l r :=
  match l, r with
  | Quantity a, Quantity b => line_eq (normalize a) (normalize b)
  | Compare op a b, Compare op' c d => compare_lines op a b op' c d
  | _, _ => false end.

Definition observe_number {X} (x : partial X Z) e : partial X Z + partial X bool :=
  match e with Quantity n => inl (interpret x n)
  | Compare op a b => inr (strict2 (relation op) (interpret x a) (interpret x b)) end.

Theorem integer_equivalent_sound l r : integer_equivalent l r = true ->
  forall X (x : partial X Z), observe_number x l = observe_number x r.
Proof.
  destruct l, r; simpl; try discriminate; intros good X x; f_equal.
  - apply line_eq_sound in good. now rewrite !normalize_sound, good.
  - now apply compare_lines_sound.
Qed.
