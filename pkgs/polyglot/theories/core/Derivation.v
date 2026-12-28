From Stdlib Require Import List Utf8.
Import ListNotations.

Inductive part (Key Word : Type) :=
| Fixed (w : Word)
| Slot (k : Key)
| Silent.

Scheme All for list.
Inductive tree (Tag Word : Type) :=
| Leaf (w : Word)
| Branch (tag : Tag) (children : list (tree Tag Word)).

Arguments Fixed {Key Word} _.
Arguments Slot {Key Word} _.
Arguments Silent {Key Word}.
Arguments Leaf {Tag Word} _.
Arguments Branch {Tag Word} _ _.

Section Derivation.
Context {Key Tag Raw Word : Type}
        (lookup : Key → Tag → option (list (part Key Word)))
        (scan : Key → Raw → option Word).

(* emit into a suffix to avoid copying the yield of a subtree *)
Fixpoint fill (rhs : list (part Key Word))
    (children : list (Key → list Word → option (list Word)))
    (tail : list Word) {struct rhs} : option (list Word) :=
  match rhs, children with
  | [], [] => Some tail
  | Fixed w :: rest, _ => option_map (cons w) (fill rest children tail)
  | Silent :: rest, _ => fill rest children tail
  | Slot k :: rest, child :: others =>
      match fill rest others tail with
      | Some suffix => child k suffix
      | None => None
      end
  | _, _ => None
  end.

Fixpoint emit (t : tree Tag Raw) (k : Key) (tail : list Word) {struct t} :=
  match t with
  | Leaf r => option_map (fun w => w :: tail) (scan k r)
  | Branch tag children =>
      match lookup k tag with
      | Some rhs => fill rhs (map emit children) tail
      | None => None
      end
  end.

Definition render k t := emit t k [].

Inductive derives : Key → tree Tag Raw → list Word → Prop :=
| token k r w :
    scan k r = Some w → derives k (Leaf r) [w]
| rule k tag children rhs ws :
    lookup k tag = Some rhs → expands rhs children ws →
    derives k (Branch tag children) ws
with expands : list (part Key Word) → list (tree Tag Raw) → list Word → Prop :=
| empty : expands [] [] []
| fixed w rhs ts ws :
    expands rhs ts ws → expands (Fixed w :: rhs) ts (w :: ws)
| slot k rhs t ts xs ys :
    derives k t xs → expands rhs ts ys →
    expands (Slot k :: rhs) (t :: ts) (xs ++ ys)
| silent rhs ts ws :
    expands rhs ts ws → expands (Silent :: rhs) ts ws.

Local Definition correct t :=
  ∀ k tail out, emit t k tail = Some out ↔
    ∃ ws, derives k t ws ∧ out = ws ++ tail.

Local Lemma fill_spec rhs ts (H : list_all _ correct ts) tail out :
  fill rhs (map emit ts) tail = Some out ↔
    ∃ ws, expands rhs ts ws ∧ out = ws ++ tail.
Proof.
  revert ts H out. induction rhs as [|[w|k|] rhs IH]; intros ts H out; simpl.
  - split.
    + destruct ts; [injection 1 as <- | discriminate].
      exists []. split; constructor.
    + intros [ws [E ->]]. now inversion E.
  - split.
    + destruct (fill rhs _ _) as [xs|] eqn:E; [injection 1 as <- | discriminate].
      apply (IH ts H) in E as [ws [parts ->]].
      exists (w :: ws). split; [now constructor | reflexivity].
    + intros [ws [E ->]]. inversion E as [|? ? ? xs parts| |]; subst.
      rewrite (proj2 (IH ts H (xs ++ tail))); [reflexivity | eauto].
  - destruct H as [|t child ts rest].
    + split; [discriminate | intros [ws [E _]]; inversion E].
    + unfold correct in child. simpl. split.
      * destruct (fill rhs _ _) as [suffix|] eqn:E; [|discriminate].
        rewrite child. intros [xs [tree ->]].
        apply (IH ts rest) in E as [ys [parts ->]].
        exists (xs ++ ys). split; [now constructor | apply app_assoc].
      * intros [ws [E ->]]. inversion E as [| |? ? ? ? xs ys tree parts|]; subst.
        rewrite (proj2 (IH ts rest (ys ++ tail))); [|eauto].
        apply child. eexists. split; [eassumption | now rewrite app_assoc].
  - rewrite (IH ts H). split.
    + intros [ws [E ->]]. exists ws. split; [now constructor | reflexivity].
    + intros [ws [E ->]]. inversion E; subst. eauto.
Qed.

Local Lemma emit_spec t : correct t.
Proof.
  induction t as [r|tag ts IH]; unfold correct; intros k tail out; simpl.
  - split.
    + destruct (scan k r) as [w|] eqn:E; [injection 1 as <- | discriminate].
      exists [w]. split; [now constructor | reflexivity].
    + intros [ws [E ->]]. inversion E as [? ? ? ok|]; subst. now rewrite ok.
  - split.
    + destruct (lookup k tag) as [rhs|] eqn:E; [|discriminate].
      rewrite (fill_spec rhs ts IH). intros [ws [parts ->]].
      exists ws. split; [now apply (rule _ _ _ rhs) | reflexivity].
    + intros [ws [E ->]]. inversion E as [|? ? ? rhs ? found parts]; subst. rewrite found.
      apply (fill_spec _ _ IH). eauto.
Qed.

Theorem render_spec k t ws : render k t = Some ws ↔ derives k t ws.
Proof.
  unfold render. rewrite (emit_spec t k [] ws). split.
  - intros [xs [H ->]]. now rewrite app_nil_r.
  - intro H. exists ws. split; [assumption | now rewrite app_nil_r].
Qed.

End Derivation.
