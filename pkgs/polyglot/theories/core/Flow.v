From Stdlib Require Import List Bool Utf8.
Import ListNotations.

Inductive step (A : Type) :=
| Assign (dst : A) (reads : list A)
| Perform (reads : list A)
| Stop (reads : list A).

Arguments Assign {A} _ _.
Arguments Perform {A} _.
Arguments Stop {A} _.

Section Flow.
Context {A : Type} (eqb : A → A → bool) (declared : list A).

Definition member names x := existsb (eqb x) names.

(* assignment checks its right hand side in the old environment *)
Fixpoint walk (initialized : list A) (code : list (step A)) : bool :=
  let ready := forallb (member initialized) in
  match code with
  | Assign dst reads :: rest =>
      member declared dst && ready reads && walk (dst :: initialized) rest
  | Perform reads :: rest => ready reads && walk initialized rest
  | [Stop reads] => ready reads
  | _ => false
  end.

Definition check initialized code :=
  forallb (member declared) initialized && walk initialized code.

Hypothesis eqb_spec : ∀ x y, eqb x y = true ↔ x = y.

Local Lemma member_spec names x : member names x = true ↔ In x names.
Proof.
  unfold member. rewrite existsb_exists. split.
  - intros [y [Hy E]]. apply eqb_spec in E. now subst.
  - intro H. exists x. split; [exact H | now apply eqb_spec].
Qed.

(* w may include a program counter and route. The operation must be total
   for this theorem, excluding failures such as a missing route attribute *)
Context {V W : Type} (eval : W → list V → W * V).

Definition store := A → option V.
Definition put (env : store) x v : store :=
  fun y => if eqb y x then Some v else env y.
Definition load (env : store) := Forall2 (fun x v => env x = Some v).

Inductive returns : store → W → list (step A) → W * V → Prop :=
| assign env w dst xs vs rest result :
    In dst declared → load env xs vs →
    returns (put env dst (snd (eval w vs))) (fst (eval w vs)) rest result →
    returns env w (Assign dst xs :: rest) result
| perform env w xs vs rest result :
    load env xs vs →
    returns env (fst (eval w vs)) rest result →
    returns env w (Perform xs :: rest) result
| stop env w xs vs :
    load env xs vs → returns env w [Stop xs] (eval w vs).

Definition domain names (env : store) :=
  ∀ x, In x names ↔ ∃ v, env x = Some v.

Local Lemma put_domain names env dst v :
  domain names env → domain (dst :: names) (put env dst v).
Proof.
  intros H x. simpl. unfold put. rewrite (H x).
  destruct (eqb x dst) eqn:E.
  - apply eqb_spec in E. subst. split; eauto.
  - split; [intros [eq|ok] | auto].
    + symmetry in eq. apply eqb_spec in eq. congruence.
    + exact ok.
Qed.

Local Lemma load_spec names env (H : domain names env) xs :
  forallb (member names) xs = true ↔ ∃ vs, load env xs vs.
Proof.
  unfold load. induction xs as [|x xs IH]; simpl.
  - split; [intro; exists []; constructor | auto].
  - rewrite andb_true_iff, member_spec, (H x), IH. split.
    + intros [[v Hv] [vs Hvs]]. exists (v :: vs). now constructor.
    + intros [vs Hvs]. inversion Hvs; subst. split; eauto.
Qed.

Local Lemma walk_spec code :
  ∀ names env w, domain names env →
    (walk names code = true ↔ ∃ result, returns env w code result).
Proof.
  induction code as [|[dst xs|xs|xs] rest IH]; intros names env w H; simpl.
  - split; [discriminate | intros [r exec]; inversion exec].
  - rewrite !andb_true_iff, member_spec, (load_spec names env H). split.
    + intros [[decl [vs reads]] tail].
      apply (IH _ _ (fst (eval w vs)) (put_domain _ _ dst (snd (eval w vs)) H)) in tail.
      destruct tail as [r next]. exists r. now apply (assign _ _ _ _ vs).
    + intros [r exec]. inversion exec; subst. split; [split; eauto |].
      eapply IH; [|eexists; eassumption]. now apply put_domain.
  - rewrite andb_true_iff, (load_spec names env H). split.
    + intros [[vs reads] tail]. apply (IH _ _ (fst (eval w vs)) H) in tail.
      destruct tail as [r next]. exists r. now apply (perform _ _ _ vs).
    + intros [r exec]. inversion exec; subst. split; [eauto |].
      eapply IH; [|eexists; eassumption]. exact H.
  - destruct rest; [|split; [discriminate | intros [r exec]; inversion exec]].
    rewrite (load_spec names env H). split.
    + intros [vs reads]. exists (eval w vs). now constructor.
    + intros [r exec]. inversion exec; subst. eauto.
Qed.

Theorem check_spec initialized env w code :
  domain initialized env →
  (check initialized code = true ↔
   incl initialized declared ∧ ∃ result, returns env w code result).
Proof.
  intro H. unfold check. rewrite andb_true_iff, forallb_forall, (walk_spec code _ _ w H).
  unfold incl. firstorder using member_spec.
Qed.

End Flow.
