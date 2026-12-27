From Stdlib Require Import List Utf8.
Import ListNotations.

Inductive fact (A : Type) :=
| Known (value : A)
| Absent
| Unknown.

Inductive update (A : Type) :=
| Write (value : A)
| Reset
| Opaque
| RequireEmpty (value : A).

Arguments Known {A} _.
Arguments Absent {A}.
Arguments Unknown {A}.
Arguments Write {A} _.
Arguments Reset {A}.
Arguments Opaque {A}.
Arguments RequireEmpty {A} _.

Section Resolution.
Context {A : Type}.

(* only absent completions survive a guarded write *)
Fixpoint analyze (parent : fact A) (changes : list (update A)) : option (fact A) :=
  match changes with
  | [] => Some parent
  | Write x :: rest => analyze (Known x) rest
  | Reset :: rest => analyze Absent rest
  | Opaque :: rest => analyze Unknown rest
  | RequireEmpty x :: rest =>
      match parent with
      | Known _ => None
      | Absent | Unknown => analyze (Known x) rest
      end
  end.

Definition denotes (f : fact A) (value : option A) :=
  match f with
  | Known x => value = Some x
  | Absent => value = None
  | Unknown => True
  end.

(* each opaque operation chooses its own concrete value, including absence *)
Fixpoint executes (input : option A) (changes : list (update A)) (output : option A) : Prop :=
  match changes with
  | [] => output = input
  | Write x :: rest => executes (Some x) rest output
  | Reset :: rest => executes None rest output
  | Opaque :: rest => ∃ next, executes next rest output
  | RequireEmpty x :: rest => input = None ∧ executes (Some x) rest output
  end.

Definition accepted parent changes output :=
  ∃ input, denotes parent input ∧ executes input changes output.

Local Lemma witness f : ∃ value, denotes f value.
Proof.
  destruct f; simpl; [eauto | eauto | now exists None].
Qed.

Local Lemma fixed_input (v : option A) (P : option A → Prop) :
  (∃ input, input = v ∧ P input) ↔ P v.
Proof.
  split; [intros [input [E H]]; now subst | intro H; exists v; auto].
Qed.

Theorem analyze_spec parent changes output :
  accepted parent changes output ↔
  match analyze parent changes with
  | Some f => denotes f output
  | None => False
  end.
Proof.
  unfold accepted. revert parent.
  induction changes as [|[x| | |x] rest IH]; intro parent; simpl.
  - split; [intros [v [H E]]; now subst | intro H; exists output; auto].
  - rewrite <- IH. simpl. rewrite fixed_input. destruct (witness parent). firstorder.
  - rewrite <- IH. simpl. rewrite fixed_input. destruct (witness parent). firstorder.
  - rewrite <- IH. simpl. destruct (witness parent). firstorder.
  - destruct parent; simpl.
    + split; [intros [v [H [E _]]]; congruence | contradiction].
    + rewrite <- IH. simpl. rewrite !fixed_input. tauto.
    + rewrite <- IH. simpl. rewrite fixed_input.
      split; [intros [v [_ [_ H]]]; assumption | intro H; exists None; auto].
Qed.

Corollary analyze_feasible parent changes :
  (∃ f, analyze parent changes = Some f) ↔ ∃ output, accepted parent changes output.
Proof.
  split.
  - intros [f E]. destruct (witness f) as [v H]. exists v. now rewrite analyze_spec, E.
  - intros [v H]. rewrite analyze_spec in H.
    destruct (analyze parent changes); [eauto | contradiction].
Qed.

Corollary analyze_rejected parent changes :
  analyze parent changes = None ↔ ¬ (∃ output, accepted parent changes output).
Proof.
  rewrite <- analyze_feasible. destruct (analyze parent changes).
  - split; [discriminate | intro H; exfalso; apply H; eauto].
  - split; [intros _ [f E]; discriminate | reflexivity].
Qed.

Corollary analyze_known parent changes x :
  analyze parent changes = Some (Known x) →
  ∀ output, accepted parent changes output ↔ output = Some x.
Proof.
  intros E output. now rewrite analyze_spec, E.
Qed.

Corollary analyze_absent parent changes :
  analyze parent changes = Some Absent →
  ∀ output, accepted parent changes output ↔ output = None.
Proof.
  intros E output. now rewrite analyze_spec, E.
Qed.

Theorem analyze_copy ancestor parent child :
  analyze ancestor (parent ++ child) =
  match analyze ancestor parent with
  | Some inherited => analyze inherited child
  | None => None
  end.
Proof.
  revert ancestor. induction parent as [|[x| | |x] rest IH]; intro ancestor; simpl; auto.
  destruct ancestor; auto.
Qed.

(* a gap may emit an arbitrary sequence, including the empty sequence *)
Fixpoint members (declarations : list (option A)) : fact (list A) :=
  match declarations with
  | [] => Known []
  | None :: _ => Unknown
  | Some x :: rest =>
      match members rest with
      | Known xs => Known (x :: xs)
      | _ => Unknown
      end
  end.

Fixpoint emits (declarations : list (option A)) (names : list A) : Prop :=
  match declarations with
  | [] => names = []
  | Some x :: rest => ∃ xs, names = x :: xs ∧ emits rest xs
  | None :: rest => ∃ extra xs, names = extra ++ xs ∧ emits rest xs
  end.

Theorem members_feasible declarations : ∃ names, emits declarations names.
Proof.
  induction declarations as [|[x|] rest [xs H]]; simpl.
  - now exists [].
  - exists (x :: xs), xs. auto.
  - exists xs, [], xs. auto.
Qed.

Theorem members_spec declarations :
  match members declarations with
  | Known xs => ∀ names, emits declarations names ↔ names = xs
  | Absent => False
  | Unknown => In None declarations ∧
      ∃ prefix suffix, ∀ extra, emits declarations (prefix ++ extra ++ suffix)
  end.
Proof.
  induction declarations as [|[x|] rest IH]; simpl.
  - tauto.
  - destruct (members rest) as [xs| |].
    + intro names. setoid_rewrite IH. firstorder congruence.
    + contradiction.
    + destruct IH as [gap [prefix [suffix H]]]. split; [now right |].
      exists (x :: prefix), suffix. intro extra. simpl. eauto.
  - split; [now left |]. destruct (members_feasible rest) as [xs H].
    exists [], xs. intro extra. now exists extra, xs.
Qed.

End Resolution.
