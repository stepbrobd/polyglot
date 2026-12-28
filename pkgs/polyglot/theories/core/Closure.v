From Stdlib Require Import List Bool Arith.PeanoNat Lia Utf8.
Import ListNotations.

(* OCaml supplies a persistent set of symbol names *)
Record sets (K S : Type) := {
  seed : list K → S;
  add : K → S → S;
  has : S → K → bool
}.
Arguments seed {K S} _ _.
Arguments add {K S} _ _ _.
Arguments has {K S} _ _ _.

Section Closure.
Context {K Container : Type} (index : sets K Container).

Definition member s k := has index s k = true.
Record set_laws : Prop := {
  has_seed : ∀ xs k, member (seed index xs) k ↔ In k xs;
  has_add : ∀ x s k, member (add index x s) k ↔ x = k ∨ member s k
}.
Hypothesis laws : set_laws.
Definition subset (P Q : K → Prop) := ∀ k, P k → Q k.

(* a rule fires once all its input symbols are present *)
Definition arrow := (list K * list K)%type.
Definition covered seen := forallb (has index seen).
Definition fire (a : arrow) seen :=
  if covered seen (fst a) then fold_right (add index) seen (snd a) else seen.
Definition closed_test seen (a : arrow) :=
  negb (covered seen (fst a)) || covered seen (snd a).

Fixpoint run (fuel : nat) rules seen :=
  if forallb (closed_test seen) rules then Some seen else
    match fuel with
    | O => None
    | S n => run n rules (fold_right fire seen rules)
    end.

Definition all (P : K → Prop) (xs : list K) := ∀ k, In k xs → P k.
Definition closed (arrows : list arrow) P :=
  ∀ a, In a arrows → all P (fst a) → all P (snd a).

Lemma covered_spec seen xs : covered seen xs = true ↔ all (member seen) xs.
Proof.
  unfold covered, all, member. now rewrite forallb_forall.
Qed.

Local Lemma added seen xs k :
  member (fold_right (add index) seen xs) k ↔ In k xs ∨ member seen k.
Proof.
  induction xs as [|x xs IH]; simpl; [tauto|].
  rewrite (has_add laws), IH. tauto.
Qed.

Local Lemma grows rules seen :
  subset (member seen) (member (fold_right fire seen rules)).
Proof.
  induction rules as [|a rules IH]; [unfold subset; auto|].
  simpl. unfold fire at 1. destruct (covered _ _); [|assumption].
  intros k H. apply added. right. now apply IH.
Qed.

Local Lemma stable rules seen P :
  closed rules P → subset (member seen) P → subset (member (fold_right fire seen rules)) P.
Proof.
  induction rules as [|a rules IH]; intros C S; [assumption|].
  specialize (IH (fun a' H => C a' (or_intror H)) S).
  simpl. unfold fire at 1. destruct (covered _ _) eqn:B; [|assumption].
  apply covered_spec in B. intros k H. apply added in H as [H|H]; [|now apply IH].
  apply (C a (or_introl eq_refl)); [|assumption].
  intros y Hy. now apply IH, B.
Qed.

Local Lemma run_spec fuel rules seeds result :
  run fuel rules seeds = Some result →
    subset (member seeds) (member result) ∧ closed rules (member result) ∧
    ∀ P, closed rules P → subset (member seeds) P → subset (member result) P.
Proof.
  revert seeds. induction fuel as [|n IH]; intro seeds; simpl;
    destruct (forallb _ _) eqn:H; try discriminate.
  all: try (
    injection 1 as <-; split; [unfold subset; auto|]; split; [|auto];
    intros a Ha ready; rewrite forallb_forall in H; specialize (H a Ha);
    unfold closed_test in H; apply covered_spec in ready; rewrite ready in H;
    simpl in H; now apply covered_spec).
  intro E. apply IH in E as [g [C I]]. split.
  - intros k K1. now apply g, grows.
  - split; [assumption|]. intros P PC PS. apply I; [assumption|]. now apply stable.
Qed.

Definition closure fuel rules seeds := run fuel rules (seed index seeds).

Theorem closure_spec fuel rules seeds result :
  closure fuel rules seeds = Some result →
    all (member result) seeds ∧ closed rules (member result) ∧
    ∀ P, closed rules P → all P seeds → subset (member result) P.
Proof.
  unfold closure. intro E. apply run_spec in E as [I [C M]]. split.
  - intros k K1. now apply I, (has_seed laws).
  - split; [assumption|]. intros P PC PS. apply M; [assumption|].
    intros k K1. now apply PS, (has_seed laws).
Qed.

Local Lemma progress rules seen a :
  In a rules → all (member seen) (fst a) → all (member (fold_right fire seen rules)) (snd a).
Proof.
  induction rules as [|r rules IH]; [intros []|]. simpl. intros [<-|H] M.
  - unfold fire at 1.
    assert (C : covered (fold_right fire seen rules) (fst r) = true).
    { apply covered_spec. intros k K1. now apply grows, M. }
    rewrite C. intros k I. apply added. now left.
  - specialize (IH H M). unfold fire at 1. destruct (covered _ _); [|assumption].
    intros k I. apply added. right. now apply IH.
Qed.

(* every unfinished pass satisfies at least one pending arrow *)
Local Definition pending seen (a : arrow) := negb (covered seen (snd a)).
Local Definition count seen rules := length (filter (pending seen) rules).

Local Lemma scan rules seen :
  forallb (closed_test seen) rules = false →
  ∃ a, In a rules ∧ all (member seen) (fst a) ∧ pending seen a = true.
Proof.
  induction rules as [|a rules IH]; simpl; [discriminate|].
  rewrite andb_false_iff. intros [H|H].
  - unfold closed_test in H. rewrite orb_false_iff, negb_false_iff in H.
    destruct H as [I M]. exists a. split; [now left|]. split.
    + now apply covered_spec.
    + unfold pending. now rewrite M.
  - destruct (IH H) as [b [I P]]. exists b. split; [now right|assumption].
Qed.

Local Lemma count_decreases xs before after :
  subset (member before) (member after) →
  count after xs ≤ count before xs ∧
  (∀ a, In a xs → pending before a = true → pending after a = false →
     count after xs < count before xs).
Proof.
  intro H. unfold count.
  induction xs as [|a xs [B S]]; simpl; [split; [lia|intros z []]|].
  assert (M : pending before a = false → pending after a = false).
  { unfold pending. rewrite !negb_false_iff, !covered_spec. intros I k K1. now apply H, I. }
  destruct (pending before a) eqn:E, (pending after a) eqn:F; simpl;
    try solve [exfalso; specialize (M eq_refl); discriminate].
  all: split; [lia|intros z [<-|I] A D; [first [congruence | lia]|specialize (S z I A D); lia]].
Qed.

Local Lemma run_exists fuel rules seeds :
  count seeds rules ≤ fuel → ∃ result, run fuel rules seeds = Some result.
Proof.
  revert seeds. induction fuel as [|n IH]; intros seeds H; simpl;
    destruct (forallb _ _) eqn:E; [eauto| |eauto|].
  all: destruct (scan rules seeds E) as [a [I [M D]]];
    assert (P : pending (fold_right fire seeds rules) a = false)
      by (apply negb_false_iff, covered_spec; now apply progress);
    pose proof (proj2 (count_decreases rules _ _ (grows rules seeds)) a I D P).
  - lia.
  - apply IH. lia.
Qed.

Local Lemma count_bound seeds rules : count seeds rules ≤ length rules.
Proof.
  unfold count. induction rules as [|a rest IH]; simpl; [lia|].
  destruct (pending seeds a); simpl; lia.
Qed.

Theorem closure_exists fuel rules seeds :
  length rules ≤ fuel → ∃ result, closure fuel rules seeds = Some result.
Proof.
  intro H. unfold closure. apply run_exists.
  eapply Nat.le_trans; [apply count_bound | assumption].
Qed.
End Closure.
