From Stdlib Require Import List Bool Arith.PeanoNat Lia Utf8.
From Polyglot Require Import Closure Derivation.
Import ListNotations.

Scheme derives_mut := Induction for derives Sort Prop
  with expands_mut := Induction for expands Sort Prop.
Combined Scheme both_mut from derives_mut, expands_mut.

Section Pruning.
Context {K T W Container : Type} (index : sets K Container) (lex : K → bool).

Record row := Row { lhs : K; tag : T; body : list (part K W) }.
Fixpoint slots (xs : list (part K W)) :=
  match xs with
  | [] => []
  | Slot k :: rest => k :: slots rest
  | _ :: rest => slots rest
  end.
Definition needed p := filter (fun k => negb (lex k)) (slots (body p)).
(* establish finite children before traversing their parents from the roots *)
Definition bottom p := (needed p, [lhs p]).
Definition top p := ([lhs p], slots (body p)).
Definition live known rows := filter (fun p => covered index known (needed p)) rows.
Definition trim rows roots :=
  let fuel := S (length rows) in
  match closure index fuel (map bottom rows) [] with
  | None => None
  | Some known =>
      let good := live known rows in
      match closure index fuel (map top good) roots with
      | None => None
      | Some seen => Some (filter (fun p => has index seen (lhs p)) good)
      end
  end.

Context (rows : list row) (roots : list K)
  (lookup : K → T → option (list (part K W))) (accept : K → W → bool).
Hypothesis laws : set_laws index.
Hypothesis table : ∀ k t xs, lookup k t = Some xs ↔ In (Row k t xs) rows.
Hypothesis inhabited : ∀ k, lex k = true ↔ ∃ w, accept k w = true.

Local Abbreviation tree_ok := (derives lookup accept).
Local Abbreviation parts_ok := (expands lookup accept).
Definition finite k := ∃ t ws, tree_ok k t ws.
Definition feasible p := all finite (slots (body p)).
(* include the child key since tags are local to a nonterminal *)
Inductive uses (p : row) : K → tree T W → Prop :=
| here ts : lookup (lhs p) (tag p) = Some (body p) →
    uses p (lhs p) (Branch (tag p) ts)
| there k name ts rhs child t :
    lookup k name = Some rhs →
    In (child, t) (combine (slots rhs) ts) →
    uses p child t →
    uses p k (Branch name ts).

Local Lemma token_finite k : lex k = true → finite k.
Proof.
  intro H. apply inhabited in H as [w Hw]. exists (Leaf w), [w]. now constructor.
Qed.

Local Lemma expand_finite rhs :
  all finite (slots rhs) → ∃ ts ws, parts_ok rhs ts ws.
Proof.
  induction rhs as [|[w|k|] rhs IH]; intro H; simpl in H.
  - exists [], []. constructor.
  - destruct (IH H) as [ts [ws D]]. exists ts, (w :: ws). now constructor.
  - destruct (H k (or_introl eq_refl)) as [t [xs D]].
    destruct (IH (fun a h => H a (or_intror h))) as [ts [ys E]].
    exists (t :: ts), (xs ++ ys). now constructor.
  - destruct (IH H) as [ts [ws D]]. exists ts, ws. now constructor.
Qed.

Local Lemma rule_finite p : In p rows → feasible p → finite (lhs p).
Proof.
  destruct p as [k t rhs]. intros H S. apply table in H.
  destruct (expand_finite rhs S) as [ts [ws D]].
  exists (Branch t ts), ws. now apply (rule _ _ k t ts rhs).
Qed.

Local Lemma needed_spec p : all finite (needed p) → feasible p.
Proof.
  intros H k I. destruct (lex k) eqn:E.
  - now apply token_finite.
  - apply H, filter_In. split; [assumption|]. now rewrite E.
Qed.

Local Lemma closed_finite : closed (map bottom rows) finite.
Proof.
  intros a H. apply in_map_iff in H as [p [<- M]]. simpl.
  intros S k [<-|[]]. apply rule_finite; [assumption|]. now apply needed_spec.
Qed.

Local Lemma all_known known (C : closed (map bottom rows) (member index known)) :
  let ready k := lex k = true ∨ member index known k in
  (∀ k t ws, tree_ok k t ws → ready k) ∧
  (∀ rhs ts ws, parts_ok rhs ts ws → all ready (slots rhs)).
Proof.
  intro ready. apply both_mut.
  - intros k w H. left. apply inhabited. now exists w.
  - intros k name ts rhs ws L E IH. right.
    apply table in L. pose proof (in_map bottom _ _ L) as M.
    apply (C _ M); [|now left].
    intros z I. apply filter_In in I as [I A]. apply negb_true_iff in A.
    destruct (IH z I); congruence.
  - intros k [].
  - intros w rhs ts ws E IH. exact IH.
  - intros k rhs t ts xs ys D IH E J z [<-|H]; auto.
  - intros rhs ts ws E IH. exact IH.
Qed.

Local Lemma live_spec fuel known p :
  closure index fuel (map bottom rows) [] = Some known →
  (In p (live known rows) ↔ In p rows ∧ feasible p).
Proof.
  intro H. apply (closure_spec index laws) in H as [_ [C I]].
  unfold live. rewrite filter_In, (covered_spec index).
  split.
  - intros [M R]. split; [assumption|]. apply needed_spec.
    intros k H. apply (I _ closed_finite); [intros z []|now apply R].
  - intros [M F]. split; [assumption|]. intros k H.
    apply filter_In in H as [H A]. apply negb_true_iff in A.
    destruct (F k H) as [t [ws D]].
    destruct (proj1 (all_known known C) k t ws D); congruence.
Qed.

Local Lemma parts_finite rhs ts ws : parts_ok rhs ts ws → all finite (slots rhs).
Proof.
  intro E. induction E; simpl; auto.
  - intros k [].
  - intros z [<-|M]; [eexists; eexists; eassumption|auto].
Qed.

Local Lemma slot_valid rhs ts ws :
  parts_ok rhs ts ws →
  ∀ child t, In (child,t) (combine (slots rhs) ts) →
  In child (slots rhs) ∧ ∃ ys, tree_ok child t ys.
Proof.
  intro E. induction E; simpl; auto.
  - intros k t [].
  - intros z u [M|M].
    + injection M as <- <-. split; [auto|eauto].
    + destruct (IHE z u M). auto.
Qed.

(* fix one subtree and construct finite witnesses for its siblings *)
Local Lemma plug rhs child t xs :
  all finite (slots rhs) → In child (slots rhs) → tree_ok child t xs →
  ∃ ts ws, parts_ok rhs ts ws ∧ In (child,t) (combine (slots rhs) ts).
Proof.
  induction rhs as [|[w|k|] rhs IH]; simpl; intros F I D; [contradiction| | |].
  - destruct (IH F I D) as [ts [ws [E H]]].
    exists ts, (w :: ws). split; [now constructor|assumption].
  - pose proof (fun a h => F a (or_intror h)) as rest.
    destruct I as [<-|I].
    + destruct (expand_finite rhs rest) as [ts [ws E]].
      exists (t :: ts), (xs ++ ws). split; [now constructor|now left].
    + destruct (IH rest I D) as [ts [ws [E H]]].
      destruct (F k (or_introl eq_refl)) as [u [ys G]].
      exists (u :: ts), (ys ++ ws). split; [now constructor|now right].
  - destruct (IH F I D) as [ts [ws [E H]]].
    exists ts, ws. split; [now constructor|assumption].
Qed.

Definition used p :=
  ∃ k t ws, In k roots ∧ render lookup accept k t = Some ws ∧ uses p k t.
Local Definition embeds k :=
  ∀ p t ws, tree_ok k t ws → uses p k t → used p.

Local Lemma roots_embed : all embeds roots.
Proof.
  intros k M p t ws D H. exists k, t, ws. now rewrite render_spec.
Qed.

Local Lemma closed_embeds fuel known :
  closure index fuel (map bottom rows) [] = Some known →
  closed (map top (live known rows)) embeds.
Proof.
  intros H a M. apply in_map_iff in M as [[k name rhs] [<- L]].
  apply (live_spec _ _ _ H) in L as [L F]. apply table in L.
  intros E child I p t xs D U.
  destruct (plug rhs child t xs F I D) as [ts [ws [P S]]].
  apply (E k (or_introl eq_refl) p (Branch name ts) ws).
  - now apply (rule _ _ k name ts rhs).
  - now apply (there _ _ _ _ rhs child t).
Qed.

Local Lemma embeds_used p : In p rows → feasible p → embeds (lhs p) → used p.
Proof.
  destruct p as [k name rhs]. intros L F E. apply table in L.
  destruct (expand_finite rhs F) as [ts [ws P]].
  apply (E (Row k name rhs) (Branch name ts) ws).
  - now apply (rule _ _ k name ts rhs).
  - now constructor.
Qed.

Local Lemma below fuel known seen p :
  closure index fuel (map bottom rows) [] = Some known →
  closed (map top (live known rows)) (member index seen) →
  ∀ k t, uses p k t → ∀ ws, tree_ok k t ws → member index seen k →
  In p (live known rows) ∧ member index seen (lhs p).
Proof.
  intros A C k t U. induction U as [ts L|k name ts rhs child u L M U IH];
    intros ws D R; inversion D as [|? ? ? rhs' ? N E]; subst.
  - split; [|assumption]. apply (live_spec _ _ _ A). split.
    + destruct p. now apply table.
    + unfold feasible. replace (body p) with rhs' by congruence. now apply (parts_finite _ _ _ E).
  - replace rhs' with rhs in E by congruence.
    destruct (slot_valid _ _ _ E _ _ M) as [I [ys D']].
    apply (IH ys D').
    assert (L' : In (Row k name rhs) (live known rows)).
    { apply (live_spec _ _ _ A). split; [now apply table|exact (parts_finite _ _ _ E)]. }
    apply (C _ (in_map top _ _ L')); [|assumption].
    intros z [<-|[]]. assumption.
Qed.

Theorem trim_spec kept :
  trim rows roots = Some kept →
  ∀ p, In p kept ↔ used p.
Proof.
  unfold trim. destruct (closure index _ (map bottom _) _) as [known|] eqn:A; [|discriminate].
  destruct (closure index _ (map top _) _) as [seen|] eqn:B; [|discriminate].
  injection 1 as <-. intro p. rewrite filter_In.
  apply (closure_spec index laws) in B as [R [C I]]. split.
  - intros [L S]. apply (live_spec _ _ _ A) in L as [L F].
    apply embeds_used; [assumption|assumption|].
    exact (I _ (closed_embeds _ _ A) roots_embed _ S).
  - intros [k [t [ws [M [D U]]]]]. apply render_spec in D.
    exact (below _ _ _ _ A C k t U ws D (R _ M)).
Qed.

Local Lemma trim_total :
  ∃ kept, trim rows roots = Some kept ∧ (∀ p, In p kept ↔ used p).
Proof.
  enough (∃ kept, trim rows roots = Some kept) as [kept E].
  { exists kept. split; [exact E|now apply trim_spec]. }
  unfold trim.
  assert (B : length (map bottom rows) ≤ S (length rows)) by (rewrite length_map; lia).
  destruct (closure_exists index laws _ _ [] B) as [known E]. rewrite E.
  assert (D : length (map top (live known rows)) ≤ S (length rows)).
  { rewrite length_map.
    unfold live. clear E B table. induction rows as [|p rest IH]; simpl; [lia|].
    destruct (covered _ _ _); simpl; lia. }
  destruct (closure_exists index laws _ _ roots D) as [seen F]. rewrite F. eauto.
Qed.

End Pruning.

Section Replay.
Context {K T W : Type} (get put : K → T → option (list (part K W)))
        (accept : K → W → bool).

Local Definition kept_tree k t :=
  ∀ p, uses get p k t → put (lhs p) (tag p) = Some (body p).

Local Lemma replay :
  (∀ k t ws, derives get accept k t ws →
    kept_tree k t → derives put accept k t ws) ∧
  (∀ rhs ts ws, expands get accept rhs ts ws →
    (∀ k t, In (k,t) (combine (slots rhs) ts) → kept_tree k t) →
    expands put accept rhs ts ws).
Proof.
  apply both_mut.
  - intros k w A _. now constructor.
  - intros k name ts rhs ws L D IH M.
    apply (rule _ _ k name ts rhs).
    + exact (M (Row k name rhs) (here get (Row k name rhs) ts L)).
    + apply IH. intros z u I p U. now apply M, (there _ _ _ _ _ rhs z u).
  - intros _. constructor.
  - intros w rhs ts ws D IH M. constructor. now apply IH.
  - intros k rhs t ts xs ys D IH E J M. apply slot.
    + apply IH. apply M. now left.
    + apply J. intros z u I. apply M. now right.
  - intros rhs ts ws D IH M. constructor. now apply IH.
Qed.

Local Lemma uses_row p k t :
  uses get p k t → get (lhs p) (tag p) = Some (body p).
Proof.
  induction 1; assumption.
Qed.

End Replay.

Section Exact.
Context {K T W Container : Type} (index : sets K Container) (lex : K → bool)
        (rows : list (@row K T W)) (roots : list K)
        (lookup : K → T → option (list (part K W))) (accept : K → W → bool).
Hypothesis laws : set_laws index.
Hypothesis table : ∀ k t xs, lookup k t = Some xs ↔ In (Row k t xs) rows.
Hypothesis inhabited : ∀ k, lex k = true ↔ ∃ w, accept k w = true.

(* each retained occurrence has a rooted witness and every tree keeps its result *)
Theorem trim_exact :
  ∃ kept, trim index lex rows roots = Some kept ∧
    (∀ p, In p kept ↔ used roots lookup accept p) ∧
    (∀ put, (∀ k name rhs, put k name = Some rhs ↔ In (Row k name rhs) kept) →
      ∀ k t, In k roots → render put accept k t = render lookup accept k t).
Proof.
  destruct (trim_total index lex rows roots lookup accept laws table inhabited)
    as [kept [E S]].
  exists kept. split; [assumption|]. split; [assumption|].
  intros put L k t R.
  assert (M : ∀ ws, render put accept k t = Some ws ↔
                         render lookup accept k t = Some ws).
  { intro ws. rewrite !render_spec. split.
    - intro D. apply (proj1 (replay put lookup accept) _ _ _ D).
      intros p U. destruct p as [a name rhs].
      apply uses_row in U. apply L in U. apply S in U.
      destruct U as [x [u [ys [_ [_ U]]]]]. exact (uses_row _ _ _ _ U).
    - intro D. apply (proj1 (replay lookup put accept) _ _ _ D).
      intros [a name rhs] U. apply L, S. exists k, t, ws.
      rewrite render_spec. auto. }
  destruct (render put accept k t) as [xs|].
  - symmetry. now apply M.
  - destruct (render lookup accept k t) as [ys|]; [now apply M|reflexivity].
Qed.
End Exact.
