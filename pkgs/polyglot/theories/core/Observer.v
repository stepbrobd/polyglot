From Stdlib Require Import List Bool Arith.PeanoNat Utf8.
From Polyglot Require Import Grouping.
Import ListNotations.

(* states index rows and letters index columns, both from zero *)
Record machine := {
  start : nat;
  blocks : list bool;
  rows : list (nat * list nat)
}.

Record certificate := {
  reachable : list nat;
  related : list (nat * nat)
}.

Definition table_ok m :=
  (start m <? length (rows m)) &&
  forallb (fun row =>
    (length (snd row) =? length (blocks m)) &&
    forallb (fun q => q <? length (rows m)) (snd row)) (rows m).

(* these nth defaults are unreachable for a valid word in a checked table *)
Definition block m a := nth a (blocks m) false.
Definition row_at m q := nth q (rows m) (0, []).
Definition step m q a := nth a (snd (row_at m q)) (length (rows m)).
Definition run m xs q := fold_left (step m) xs q.
Definition output m q := fst (row_at m q).
Definition valid m xs := forallb (fun a => a <? length (blocks m)) xs.

(* host rejection is an output label, None means malformed input *)
Definition observe m xs :=
  if table_ok m && valid m xs then Some (output m (run m xs (start m))) else None.

Definition every_letter m f := forallb f (seq 0 (length (blocks m))).
Definition member c q := existsb (Nat.eqb q) (reachable c).
Definition relates c x y :=
  existsb (fun pair => (x =? fst pair) && (y =? snd pair)) (related c).

Definition check_state m c q :=
  (q <? length (rows m)) &&
  every_letter m (fun a => member c (step m q a)) &&
  every_letter m (fun a => every_letter m (fun b =>
    Bool.eqb (block m a) (block m b) ||
    relates c (step m (step m q a) b) (step m (step m q b) a))).

Definition check_pair m c pair :=
  let '(x, y) := pair in
  member c x && member c y && (output m x =? output m y) &&
  every_letter m (fun a => relates c (step m x a) (step m y a)).

Definition check m c :=
  table_ok m && member c (start m) &&
  forallb (check_state m c) (reachable c) &&
  forallb (check_pair m c) (related c).

(* each step uses an actual table entry, including steps from unreachable states *)
Theorem table_total m (ok : table_ok m = true) :
  start m < length (rows m) ∧
  ∀ q a, q < length (rows m) → a < length (blocks m) →
    nth_error (rows m) q = Some (row_at m q) ∧
    nth_error (snd (row_at m q)) a = Some (step m q a) ∧
    step m q a < length (rows m).
Proof.
  unfold table_ok in ok. apply andb_true_iff in ok as [initial width].
  split; [now apply Nat.ltb_lt | intros q a Hq Ha].
  rewrite forallb_forall in width.
  specialize (width (row_at m q) (nth_In _ _ Hq)).
  apply andb_true_iff in width as [width bounds].
  apply Nat.eqb_eq in width. rewrite <- width in Ha.
  repeat split; try now apply nth_error_nth'.
  apply Nat.ltb_lt. rewrite forallb_forall in bounds.
  apply bounds. now apply nth_In.
Qed.

(* a reported label must come from an actual execution in the table *)
Inductive emits (m : machine) : nat → list nat → nat → Prop :=
| finish q row :
    nth_error (rows m) q = Some row → emits m q [] (fst row)
| consume q row a r xs result :
    nth_error (rows m) q = Some row →
    nth_error (snd row) a = Some r →
    emits m r xs result →
    emits m q (a :: xs) result.

Theorem observe_sound m xs result :
  observe m xs = Some result → emits m (start m) xs result.
Proof.
  unfold observe. destruct (_ && _) eqn:ok; [|discriminate].
  apply andb_true_iff in ok as [table word].
  apply table_total in table as [initial total].
  injection 1 as E. subst result.
  generalize (start m) initial. clear initial.
  induction xs as [|a xs IH]; intros q Hq.
  - apply finish. now apply nth_error_nth'.
  - apply andb_true_iff in word as [Ha rest]. apply Nat.ltb_lt in Ha.
    destruct (total q a Hq Ha) as [row [edge bound]].
    eapply consume; [exact row | exact edge | now apply IH].
Qed.

Local Lemma member_in c q : member c q = true → In q (reachable c).
Proof.
  unfold member. rewrite existsb_exists. intros [r [Hr E]].
  apply Nat.eqb_eq in E. now subst.
Qed.

Local Lemma relates_in c x y : relates c x y = true → In (x, y) (related c).
Proof.
  unfold relates. rewrite existsb_exists. intros [[u v] [H E]].
  apply andb_true_iff in E as [Ex Ey].
  apply Nat.eqb_eq in Ex. apply Nat.eqb_eq in Ey. now rewrite Ex, Ey.
Qed.

Local Lemma each m f a :
  every_letter m f = true → (a <? length (blocks m)) = true → f a = true.
Proof.
  unfold every_letter. rewrite forallb_forall, Nat.ltb_lt.
  intros H Ha. apply H, in_seq. split; [apply Nat.le_0_l | exact Ha].
Qed.

Local Lemma run_reachable m c (states : forallb (check_state m c) (reachable c) = true) xs :
  ∀ q, In q (reachable c) → valid m xs = true → In (run m xs q) (reachable c).
Proof.
  rewrite forallb_forall in states.
  induction xs as [|a xs IH]; intros q Hq word; [exact Hq |].
  apply andb_true_iff in word as [Ha rest].
  specialize (states q Hq). unfold check_state in states.
  repeat rewrite andb_true_iff in states. destruct states as [[_ closed] _].
  apply IH; [apply member_in; exact (each _ _ _ closed Ha) | exact rest].
Qed.

Local Lemma same_suffix m c (pairs : forallb (check_pair m c) (related c) = true) xs :
  ∀ x y, In (x, y) (related c) → valid m xs = true →
    output m (run m xs x) = output m (run m xs y).
Proof.
  rewrite forallb_forall in pairs.
  induction xs as [|a xs IH]; intros x y Hxy word;
    specialize (pairs (x,y) Hxy); unfold check_pair in pairs;
    repeat rewrite andb_true_iff in pairs; destruct pairs as [[_ equal] closed].
  - now apply Nat.eqb_eq.
  - apply andb_true_iff in word as [Ha rest].
    apply IH; [apply relates_in; exact (each _ _ _ closed Ha) | exact rest].
Qed.

Theorem check_sound m c (ok : check m c = true) :
  ∀ xs, observe m (group (block m) xs) = observe m xs.
Proof.
  unfold check in ok. repeat rewrite andb_true_iff in ok.
  destruct ok as [[[table initial] states] pairs].
  apply (proj2 (group_preserves_iff (block m) (observe m))).
  intros pre post a b cross.
  unfold observe, valid, run. rewrite table, !forallb_app, !fold_left_app.
  cbn [forallb fold_left andb].
  rewrite (andb_assoc (a <? _) (b <? _)), (andb_assoc (b <? _) (a <? _)),
    (andb_comm (b <? _) (a <? _)).
  destruct (_ && _) eqn:word; [|reflexivity].
  repeat rewrite andb_true_iff in word. destruct word as [prefix [[Ha Hb] suffix]].
  pose proof (run_reachable m c states pre _ (member_in _ _ initial) prefix) as Hq.
  rewrite forallb_forall in states. specialize (states _ Hq).
  unfold check_state in states. apply andb_true_iff in states as [_ swaps].
  pose proof (each _ _ _ (each _ _ _ swaps Ha) Hb) as pair.
  apply orb_true_iff in pair as [E | related].
  - now apply Bool.eqb_prop in E.
  - f_equal. exact (same_suffix m c pairs post _ _ (relates_in _ _ _ related) suffix).
Qed.
