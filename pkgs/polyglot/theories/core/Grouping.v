From Stdlib Require Import List Utf8.
Import ListNotations.

Definition group {A : Type} (p : A → bool) (xs : list A) : list A :=
  let '(yes, no) := partition p xs in yes ++ no.

Section TwoBlocks.
Context {A R : Type} (p : A → bool) (observe : list A → R).

(* rejection is an outcome of observe, and later items can expose a swap *)
Definition commutes : Prop :=
  ∀ pre post x y, p x ≠ p y →
    observe (pre ++ x :: y :: post) = observe (pre ++ y :: x :: post).

Lemma partition_swap pre post x y :
  p x ≠ p y →
  partition p (pre ++ x :: y :: post) = partition p (pre ++ y :: x :: post).
Proof.
  intro H. rewrite !partition_as_filter, !filter_app. simpl.
  destruct (p x), (p y); contradiction || reflexivity.
Qed.

(* move a second-block item across only the first-block items of xs *)
Local Lemma move_right (swap : commutes) x (Hx : p x = false) xs :
  ∀ pre post,
    observe (pre ++ x :: filter p xs ++ post) =
    observe (pre ++ filter p xs ++ x :: post).
Proof.
  induction xs as [|y ys IH]; intros pre post; simpl.
  - reflexivity.
  - destruct (p y) eqn:Hy; simpl.
    + rewrite (swap pre _ x y) by congruence.
      specialize (IH (pre ++ [y]) post). rewrite <- !app_assoc in IH. exact IH.
    + apply IH.
Qed.

Theorem group_preserves_iff :
  (∀ xs, observe (group p xs) = observe xs) ↔ commutes.
Proof.
  split.
  - intros stable pre post x y H.
    rewrite <- (stable (pre ++ x :: y :: post)), <- (stable (pre ++ y :: x :: post)).
    unfold group. rewrite (partition_swap pre post x y H). reflexivity.
  - intros swap xs.
    enough (∀ pre, observe (pre ++ group p xs) = observe (pre ++ xs))
      as H by exact (H []).
    unfold group. rewrite partition_as_filter. simpl.
    induction xs as [|x xs IH]; intro pre; simpl.
    + reflexivity.
    + specialize (IH (pre ++ [x])). rewrite <- !app_assoc in IH.
      destruct (p x) eqn:Hx; simpl.
      * exact IH.
      * rewrite <- (move_right swap x Hx xs pre). exact IH.
Qed.

(* the two fields determine the observation exactly under this law *)
Theorem factorization_iff :
  (∃ read : list A * list A → R, ∀ xs, observe xs = read (partition p xs)) ↔ commutes.
Proof.
  split.
  - intros [read factors] pre post x y H.
    rewrite !factors, (partition_swap pre post x y H). reflexivity.
  - intro swap. exists (fun '(yes, no) => observe (yes ++ no)).
    intro xs. rewrite <- (proj2 group_preserves_iff swap xs).
    unfold group. destruct (partition p xs). reflexivity.
Qed.
End TwoBlocks.

Corollary group_preserves_projections {A : Type} (p : A → bool) xs :
  partition p (group p xs) = partition p xs.
Proof.
  apply (proj2 (group_preserves_iff p (partition p))). exact (partition_swap p).
Qed.
