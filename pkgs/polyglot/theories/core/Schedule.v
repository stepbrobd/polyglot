From Stdlib Require Import List Bool Permutation Utf8.
From Polyglot Require Import Template.
Import ListNotations.

Section Order.
Context {A : Type} (eqb : A → A → bool).

(* a pair constrains one dependency, a longer chain fixes relative order *)
Inductive subsequence : list A → list A → Prop :=
| empty ys : subsequence [] ys
| keep x xs ys : subsequence xs ys → subsequence (x :: xs) (x :: ys)
| skip y xs ys : subsequence xs ys → subsequence xs (y :: ys).

Fixpoint follows (xs ys : list A) {struct ys} : bool :=
  match xs, ys with
  | [], _ => true
  | _ :: _, [] => false
  | x :: rest, y :: tail => follows (if eqb x y then rest else xs) tail
  end.

Fixpoint unique (xs : list A) : bool :=
  match xs with
  | [] => true
  | x :: rest => negb (existsb (eqb x) rest) && unique rest
  end.

Definition check declared constraints proposed :=
  unique declared && complete eqb declared proposed &&
  forallb (fun chain => follows chain proposed) constraints.

Hypothesis eqb_spec : ∀ x y, eqb x y = true ↔ x = y.

Local Lemma unique_spec xs : unique xs = true ↔ NoDup xs.
Proof.
  induction xs as [|x xs IH]; simpl.
  - split; constructor.
  - rewrite andb_true_iff, negb_true_iff, IH, NoDup_cons_iff.
    rewrite <- not_true_iff_false, existsb_exists.
    setoid_rewrite eqb_spec. firstorder congruence.
Qed.

(* matching the earliest possible occurrence leaves room for the rest *)
Local Lemma drop_head xs ys : subsequence xs ys → subsequence (tl xs) ys.
Proof.
  intro H. induction H; simpl; [apply empty | now apply skip | now apply skip].
Qed.

Local Lemma follows_spec xs ys : follows xs ys = true ↔ subsequence xs ys.
Proof.
  revert xs. induction ys as [|y ys IH]; intros [|x xs]; simpl.
  - split; constructor.
  - split; [discriminate | inversion 1].
  - split; constructor.
  - rewrite IH. destruct (eqb x y) eqn:E.
    + apply eqb_spec in E. subst y. split; [apply keep |].
      intro H. inversion H; subst; [assumption | now apply (drop_head (x :: xs))].
    + split; [apply skip |]. intro H. inversion H; subst; [|assumption].
      rewrite (proj2 (eqb_spec _ _) eq_refl) in E. discriminate.
Qed.

Theorem check_spec declared constraints proposed :
  check declared constraints proposed = true ↔
  NoDup declared ∧ Permutation declared proposed ∧
  ∀ chain, In chain constraints → subsequence chain proposed.
Proof.
  unfold check. rewrite !andb_true_iff, unique_spec, complete_spec by assumption.
  rewrite forallb_forall. setoid_rewrite follows_spec. tauto.
Qed.
End Order.
