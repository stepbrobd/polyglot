From Stdlib Require Import List Utf8.

Definition group {A : Type} (p : A → bool) (xs : list A) : list A :=
  filter p xs ++ filter (fun x => negb (p x)) xs.

Lemma group_swap {A : Type} (p : A → bool) (x y : A) (xs : list A) :
  p x = true → p y = false →
  group p (x :: y :: xs) = group p (y :: x :: xs).
Proof.
  intros Hx Hy. unfold group. simpl. rewrite Hx, Hy. reflexivity.
Qed.
