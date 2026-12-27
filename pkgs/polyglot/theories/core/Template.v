From Stdlib Require Import List Permutation Utf8.
Import ListNotations.

Section Slots.
Context {A : Type} (eqb : A → A → bool).

(* consume one declaration per slot, retaining unmatched declarations *)
Fixpoint consume (slot : A) (args : list A) : option (list A) :=
  match args with
  | [] => None
  | arg :: rest =>
      if eqb slot arg then Some rest
      else option_map (cons arg) (consume slot rest)
  end.

Fixpoint complete (args slots : list A) : bool :=
  match slots with
  | [] => match args with [] => true | _ => false end
  | slot :: rest =>
      match consume slot args with
      | None => false
      | Some pending => complete pending rest
      end
  end.

Hypothesis eqb_spec : ∀ x y, eqb x y = true ↔ x = y.

Local Lemma consume_spec slot args :
  match consume slot args with
  | None => ¬ In slot args
  | Some pending => Permutation args (slot :: pending)
  end.
Proof.
  induction args as [|arg args IH]; simpl.
  - tauto.
  - destruct (eqb slot arg) eqn:E.
    + apply eqb_spec in E. subst. reflexivity.
    + destruct (consume slot args) as [pending|]; simpl.
      * transitivity (arg :: slot :: pending).
        -- now apply perm_skip.
        -- apply perm_swap.
      * intros [Heq | Hin].
        -- symmetry in Heq. apply eqb_spec in Heq. congruence.
        -- contradiction.
Qed.

Theorem complete_spec args slots :
  complete args slots = true ↔ Permutation args slots.
Proof.
  revert args. induction slots as [|slot slots IH]; intro args; simpl.
  - destruct args as [|arg args].
    + split; reflexivity.
    + split; [discriminate | intro H].
      symmetry in H. now apply Permutation_nil in H.
  - pose proof (consume_spec slot args) as H.
    destruct (consume slot args) as [pending|].
    + rewrite IH, H. split.
      * apply perm_skip.
      * apply Permutation_cons_inv.
    + split; [discriminate | intro P].
      exfalso. apply H. rewrite P. apply in_eq.
Qed.

Corollary complete_unique args slots :
  NoDup args →
  (complete args slots = true ↔
    NoDup slots ∧ (∀ arg, In arg args ↔ In arg slots)).
Proof.
  intro unique. rewrite complete_spec. split.
  - intro P. split.
    + now apply (Permutation_NoDup P).
    + intro arg. now rewrite P.
  - intros [once same]. now apply NoDup_Permutation.
Qed.
End Slots.
