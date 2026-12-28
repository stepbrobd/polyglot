From stdpp Require Import prelude.
Local Open Scope Z_scope.
Set Warnings "-clear-no-such-hyp".

(* a set is a union of inclusive intervals *)
Definition interval := (Z * Z)%type.
Definition set := list interval.

Definition within (r : interval) x := r.1 <= x <= r.2.
Instance set_elem_of : ElemOf Z set := λ x s, Exists (λ r, within r x) s.

Instance set_elem_of_dec x (s : set) : Decision (x ∈ s).
Proof. unfold elem_of, set_elem_of, within. apply _. Defined.

Definition between lo hi : set := if lo <=? hi then [(lo, hi)] else [].
Definition image (f : interval → interval) (s : set) : set :=
  flat_map (λ r, between (f r).1 (f r).2) s.

Definition meet (r s : interval) := (Z.max r.1 s.1, Z.min r.2 s.2).
Definition inter (a b : set) : set := flat_map (λ r, image (meet r) b) a.

Definition without (r : interval) (s : set) : set :=
  flat_map (λ u, between u.1 (Z.min u.2 (r.1 - 1)) ++ between (Z.max u.1 (r.2 + 1)) u.2) s.
Definition minus (u s : set) : set := foldr without u s.

(* integer arithmetic on one operand. Within marks the type of an intermediate
   result. Choice depends on another value, so both results can occur *)
Inductive expr :=
| Slot
| Const (n : Z)
| Shift (n : Z) (e : expr)
| Scale (n : positive) (e : expr)
| Quot (n : positive) (e : expr)
| Within (r : interval) (e : expr)
| Choice (a b : expr).

(* conv is the conversion that the C compiler applies for a type *)
Fixpoint results (conv : interval → Z → Z) (e : expr) (x : Z) : list Z :=
  match e with
  | Slot => [x]
  | Const n => [n]
  | Shift n e => (λ v, v + n) <$> results conv e x
  | Scale n e => (λ v, v * Zpos n) <$> results conv e x
  | Quot n e => (λ v, Z.quot v (Zpos n)) <$> results conv e x
  | Within r e => conv r <$> results conv e x
  | Choice a b => results conv a x ++ results conv b x
  end.

(* operands for which each marked result is representable and the last lies in t *)
Fixpoint exact (u : set) (e : expr) (t : set) : set :=
  match e with
  | Slot => inter u t
  | Const n => if existsb (λ r, (r.1 <=? n) && (n <=? r.2)) t then u else []
  | Shift n e => exact u e (image (λ r, (r.1 - n, r.2 - n)) t)
  | Scale n e => exact u e (image (λ r, (- (- r.1 / Zpos n), r.2 / Zpos n)) t)
  | Quot n e =>
      let lo l := if l <=? 0 then (l - 1) * Zpos n + 1 else l * Zpos n in
      let hi h := if h <? 0 then h * Zpos n else (h + 1) * Zpos n - 1 in
      exact u e (image (λ r, (lo r.1, hi r.2)) t)
  | Within r e => exact u e (inter [r] t)
  | Choice a b => inter (exact u a t) (exact u b t)
  end.

(* a test converts an expression to type r and compares it with a set *)
Inductive cond :=
| Test (e : expr) (r : interval) (s : set)
| And (a b : cond)
| Or (a b : cond)
| Not (c : cond)
| Open.

(* outcomes that some value of the unmodeled terms can produce *)
Fixpoint outcome conv (c : cond) (x : Z) (b : bool) : Prop :=
  match c with
  | Test e r s => ∃ v, v ∈ results conv (Within r e) x ∧ (b = true ↔ v ∈ s)
  | And p q => ∃ y z, outcome conv p x y ∧ outcome conv q x z ∧ b = y && z
  | Or p q => ∃ y z, outcome conv p x y ∧ outcome conv q x z ∧ b = y || z
  | Not p => outcome conv p x (negb b)
  | Open => True
  end.

(* operands that surely satisfy the condition and that surely violate it *)
Fixpoint settle (u : set) (c : cond) : set * set :=
  match c with
  | Test e r s => (exact u (Within r e) s, exact u (Within r e) (minus [r] s))
  | And p q =>
      let (t, f) := settle u p in let (t', f') := settle u q in
      (inter t t', f ++ minus f' f)
  | Or p q =>
      let (t, f) := settle u p in let (t', f') := settle u q in
      (t ++ minus t' t, inter f f')
  | Not p => let (t, f) := settle u p in (f, t)
  | Open => ([], [])
  end.

(* r is the type of the destination *)
Inductive step :=
| Store (r : interval) (e : expr)
| Reject (c : cond).

Definition admit (u : set) (s : step) : set :=
  match s with
  | Store r e => exact u (Within r e) [r]
  | Reject c => minus u (settle u c).1
  end.

Definition bounds (u : set) (steps : list step) : set := fold_left admit steps u.

Lemma elem_flat {A} (f : A → set) xs (x : Z) : x ∈ flat_map f xs ↔ ∃ a, a ∈ xs ∧ x ∈ f a.
Proof.
  induction xs as [|a xs IH]; simpl; [split; [by inversion 1 | set_solver]|].
  unfold elem_of at 1, set_elem_of. rewrite Exists_app. fold (x ∈ f a) (x ∈ flat_map f xs).
  rewrite IH. set_solver.
Qed.

Lemma elem_mem x (s : set) : x ∈ s ↔ ∃ r, r ∈ s ∧ within r x.
Proof. apply Exists_exists. Qed.

Lemma elem_app x (a b : set) : x ∈ a ++ b ↔ x ∈ a ∨ x ∈ b.
Proof. apply Exists_app. Qed.

Lemma elem_one x (r : interval) : x ∈ [r] ↔ within r x.
Proof. unfold elem_of, set_elem_of. rewrite Exists_cons, Exists_nil. tauto. Qed.

Lemma elem_between x lo hi : x ∈ between lo hi ↔ lo <= x <= hi.
Proof.
  unfold between. destruct (Z.leb_spec lo hi); [apply elem_one|].
  split; [by inversion 1 | lia].
Qed.

Lemma elem_image f g s x :
  (∀ r, (f r).1 <= x <= (f r).2 ↔ within r (g x)) → x ∈ image f s ↔ g x ∈ s.
Proof.
  intros E. unfold image. rewrite elem_flat, elem_mem. by setoid_rewrite elem_between; setoid_rewrite E.
Qed.

Lemma elem_inter x a b : x ∈ inter a b ↔ x ∈ a ∧ x ∈ b.
Proof.
  unfold inter, image. rewrite elem_flat, !elem_mem. setoid_rewrite elem_flat.
  setoid_rewrite elem_between. unfold within. simpl. split.
  - intros (r & ? & s & ? & ?). split; [exists r | exists s]; split; auto; lia.
  - intros [(r & ? & ?) (s & ? & ?)]. exists r. split; [done|]. exists s. split; [done|lia].
Qed.

Lemma elem_without x r s : x ∈ without r s ↔ x ∈ s ∧ ¬ within r x.
Proof.
  unfold without. rewrite elem_flat, elem_mem. setoid_rewrite elem_app.
  setoid_rewrite elem_between. unfold within. split.
  - intros (u & ? & ?). split; [exists u; split; [done|]|]; lia.
  - intros [(u & ? & ?) ?]. exists u. split; [done|lia].
Qed.

Lemma elem_minus x u s : x ∈ minus u s ↔ x ∈ u ∧ x ∉ s.
Proof.
  induction s as [|r s IH]; simpl.
  - split; [intros ?; split; [done | by inversion 1] | tauto].
  - rewrite elem_without, IH, (elem_app x [r] s), elem_one. tauto.
Qed.

(* evaluation that requires each marked result to be representable *)
Fixpoint keeps (e : expr) (x : Z) (P : Z → Prop) : Prop :=
  match e with
  | Slot => P x
  | Const n => P n
  | Shift n e => keeps e x (λ v, P (v + n))
  | Scale n e => keeps e x (λ v, P (v * Zpos n))
  | Quot n e => keeps e x (λ v, P (Z.quot v (Zpos n)))
  | Within r e => keeps e x (λ v, within r v ∧ P v)
  | Choice a b => keeps a x P ∧ keeps b x P
  end.

Lemma keeps_ext e : ∀ x P Q, (∀ v, P v ↔ Q v) → keeps e x P ↔ keeps e x Q.
Proof. induction e; intros x P Q E; simpl; try naive_solver. all: apply IHe; naive_solver. Qed.

(* division truncates toward zero *)
Lemma quot_bounds l h m v : 0 < m →
  (if l <=? 0 then (l - 1) * m + 1 else l * m) <= v
    <= (if h <? 0 then h * m else (h + 1) * m - 1)
  ↔ l <= Z.quot v m <= h.
Proof.
  intros M. pose proof (Z.quot_rem' v m).
  assert (0 <= v ∧ 0 <= Z.rem v m < m ∨ v <= 0 ∧ - m < Z.rem v m <= 0).
  { destruct (Z.le_ge_cases 0 v); [left | right]; split; auto;
      [apply Z.rem_bound_pos | apply Z.rem_bound_pos_neg]; lia. }
  generalize dependent (Z.rem v m). generalize (Z.quot v m). intros q r ? ?.
  destruct (Z.leb_spec l 0), (Z.ltb_spec h 0); split; nia.
Qed.

Lemma exact_spec e : ∀ u t x, x ∈ exact u e t ↔ x ∈ u ∧ keeps e x (λ v, v ∈ t).
Proof.
  induction e as [|n|n e IH|n e IH|n e IH|r e IH|a IHa b IHb]; intros u t x; cbn [exact keeps].
  - apply elem_inter.
  - replace (existsb _ t) with (bool_decide (n ∈ t)); [case_bool_decide; [tauto|]|].
    + split; [by inversion 1 | tauto].
    + apply eq_true_iff_eq. rewrite bool_decide_eq_true, existsb_exists, elem_mem.
      unfold within. setoid_rewrite list_elem_of_In. split; intros (r & ? & ?); exists r; split; auto; lia.
  - rewrite IH. apply and_iff_compat_l, keeps_ext. intros v.
    apply (elem_image _ (λ v, v + n)). intros r. unfold within. simpl. lia.
  - rewrite IH. apply and_iff_compat_l, keeps_ext. intros v.
    apply (elem_image _ (λ v, v * Zpos n)). intros r. unfold within. simpl.
    pose proof (Z.div_mod (- r.1) (Zpos n)). pose proof (Z.mod_pos_bound (- r.1) (Zpos n)).
    pose proof (Z.div_mod r.2 (Zpos n)). pose proof (Z.mod_pos_bound r.2 (Zpos n)).
    split; nia.
  - rewrite IH. apply and_iff_compat_l, keeps_ext. intros v.
    apply (elem_image _ (λ v, Z.quot v (Zpos n))). intros r. by apply quot_bounds.
  - rewrite IH. apply and_iff_compat_l, keeps_ext. intros v. by rewrite elem_inter, elem_one.
  - rewrite elem_inter, IHa, IHb. tauto.
Qed.

Definition faithful (conv : interval → Z → Z) := ∀ r v, within r v → conv r v = v.

Lemma faithful_map conv r vs : faithful conv → Forall (within r) vs → conv r <$> vs = vs.
Proof. intros F. induction 1; simpl; [done|]. by f_equal; [apply F|]. Qed.

(* no conversion changes a value that is kept *)
Lemma keeps_results conv e : faithful conv → ∀ x P,
  keeps e x P → results conv e x = results (λ _ v, v) e x ∧ Forall P (results conv e x).
Proof.
  intros F. induction e as [|n|n e IH|n e IH|n e IH|r e IH|a IHa b IHb]; intros x P H; simpl in *.
  1-2: by rewrite Forall_singleton.
  1-3: apply IH in H as [<- H]; by rewrite Forall_fmap.
  - apply IH in H as [<- [R ?]%Forall_and]. rewrite list_fmap_id, faithful_map; auto.
  - destruct H as [[<- ?]%IHa [<- ?]%IHb]. rewrite Forall_app. tauto.
Qed.

Lemma settle_spec conv u c x b : faithful conv → outcome conv c x b →
  (x ∈ (settle u c).1 → b = true) ∧ (x ∈ (settle u c).2 → b = false).
Proof.
  intros F. revert b.
  induction c as [e r s|p IHp q IHq|p IHp q IHq|p IHp|]; intros b H; cbn [settle outcome] in *.
  - destruct H as (v & V & E).
    assert (T : ∀ t, x ∈ exact u (Within r e) t → v ∈ t).
    { intros t [_ K]%exact_spec. apply (keeps_results conv) in K as [_ K]; [|done].
      rewrite Forall_forall in K. auto. }
    split; intros M%T; [tauto|]. apply elem_minus in M as [_ M]. destruct b; tauto.
  - destruct H as (y & z & Y%IHp & Z%IHq & ->). destruct (settle u p), (settle u q). simpl in *.
    rewrite elem_inter, elem_app, elem_minus. destruct y, z; naive_solver.
  - destruct H as (y & z & Y%IHp & Z%IHq & ->). destruct (settle u p), (settle u q). simpl in *.
    rewrite elem_inter, elem_app, elem_minus. destruct y, z; naive_solver.
  - apply IHp in H. destruct (settle u p). simpl in *. destruct b; naive_solver.
  - split; by inversion 1.
Qed.

(* the stored results fit the destination and equal those of integer arithmetic *)
Definition preserves conv s x :=
  match s with
  | Store r e =>
      results conv (Within r e) x = results (λ _ v, v) e x
      ∧ Forall (within r) (results (λ _ v, v) e x)
  | Reject c => True
  end.

Definition loses s x :=
  match s with
  | Store r e => ¬ keeps e x (within r)
  | Reject c => ∀ conv b, faithful conv → outcome conv c x b → b = true
  end.

(* every store writes an admitted operand without changing it *)
Theorem bounds_preserve conv u steps x :
  faithful conv → x ∈ bounds u steps → x ∈ u ∧ Forall (λ s, preserves conv s x) steps.
Proof.
  intros F. revert u. induction steps as [|s steps IH]; intros u; [done|].
  simpl. intros [M ?]%IH. rewrite Forall_cons. destruct s as [r e|c]; cbn [admit preserves] in *.
  - apply exact_spec in M as [? K]. cbn [keeps] in K.
    apply (keeps_results conv) in K as [<- [R _]%Forall_and]; [|done].
    cbn [results]. rewrite faithful_map; auto.
  - apply elem_minus in M. tauto.
Qed.

(* an operand is dropped only when a store changes it or a check surely rejects it *)
Theorem bounds_complete u steps x : x ∈ u → x ∉ bounds u steps → Exists (λ s, loses s x) steps.
Proof.
  revert u. induction steps as [|s steps IH]; intros u U N; [done|].
  rewrite Exists_cons. simpl in N.
  destruct (decide (x ∈ admit u s)) as [M|M]; [right; by apply (IH (admit u s))|].
  left. destruct s as [r e|c]; cbn [admit loses] in *.
  - intros K. apply M, exact_spec. split; [done|]. simpl. eapply keeps_ext, K.
    intros v. rewrite elem_one. tauto.
  - intros conv b F O. apply (settle_spec conv u) in O as [O _]; [|done]. apply O.
    destruct (decide (x ∈ (settle u c).1)); [done|]. destruct M. by apply elem_minus.
Qed.
