module

public import Asymptotics.Families.EdgeBoundOpt
public import Asymptotics.Basic.ClosedWindow
import Mathlib.Topology.Maps.Proper.Basic

set_option linter.style.header false

/-! # Closed comparisons for exact shape selection

Use an auxiliary flag for the branch. At zero flag, each feasible
positive shape increment in a fixed interval must have a nearby
competitor losing at most a quadratic amount. Quantifying over a
compact space of competitors preserves closedness.

## Deviations

The condition is a necessary comparison on windows containing the
incremented trials. It leaves both flags possible when an optimizer
lies on the shape bound with zero one-sided derivative.
-/

@[expose] public section

open Set
namespace Asymptotics.ThinEdge

abbrev BoundTrial (B δ : ℝ) := SoftBox B δ ⊕ RegBox B
abbrev BoundField (B δ : ℝ) := ℝ × C(BoundTrial B δ, ℝ)

noncomputable def boundReg {B δ : ℝ} : BoundTrial B δ → JointParam :=
  Sum.elim (fun t ↦ t.2.2.val) (fun t ↦ t.val)

noncomputable def boundEdge {B δ : ℝ} : BoundTrial B δ → ℝ × ℝ :=
  Sum.elim (fun t ↦ (t.1.val, t.2.1.val)) (fun _ ↦ (0, 0))

def BoundGood {B δ : ℝ} (C : ℝ) (p : BoundField B δ) (t : BoundTrial B δ)
    (k : unitInterval) : Prop :=
  0 ≤ boundReg t 1 ∧ (∀ j, 0 ≤ boundReg j 1 → p.2 j ≤ p.2 t) ∧
    ((k.val = 1 ∧ boundReg t 1 = 0) ∨
      (k.val = 0 ∧ ∀ u ∈ Icc (0 : ℝ) 1, ∃ j, boundEdge j = boundEdge t ∧
        boundReg j = boundReg t + u • shapeAxis ∧ p.2 t - C * u^2 ≤ p.2 j))

variable {B δ : ℝ}

theorem boundReg_cont : Continuous (boundReg (B := B) (δ := δ)) := by
  unfold boundReg
  exact Continuous.sumElim (by fun_prop) continuous_subtype_val

theorem boundEdge_cont : Continuous (boundEdge (B := B) (δ := δ)) := by
  unfold boundEdge
  exact Continuous.sumElim (by fun_prop) continuous_const

local notation "T" => BoundTrial B δ
local notation "W" => BoundField B δ × (T × unitInterval)

private theorem bound_eval_cont : Continuous (fun z : W ↦ z.1.2 z.2.1) :=
  continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd.fst)

private theorem bound_step_closed (C u : ℝ) :
    IsClosed {z : W | ∃ j : T, boundEdge j = boundEdge z.2.1 ∧
      boundReg j = boundReg z.2.1 + u • shapeAxis ∧ z.1.2 z.2.1 - C * u^2 ≤ z.1.2 j} := by
  let S := {q : W × T | boundEdge q.2 = boundEdge q.1.2.1 ∧
    boundReg q.2 = boundReg q.1.2.1 + u • shapeAxis ∧
      q.1.1.2 q.1.2.1 - C * u^2 ≤ q.1.1.2 q.2}
  have hs : IsClosed S := by
    unfold S
    rw [ofPred_and, ofPred_and]
    exact (isClosed_eq (boundEdge_cont.comp continuous_snd)
      (boundEdge_cont.comp continuous_fst.snd.fst)).inter
      ((isClosed_eq (boundReg_cont.comp continuous_snd)
        ((boundReg_cont.comp continuous_fst.snd.fst).add continuous_const)).inter
      (isClosed_le ((bound_eval_cont.comp continuous_fst).sub continuous_const)
        (continuous_eval.comp (continuous_fst.fst.snd.prodMk continuous_snd))))
  convert! isClosedMap_fst_of_compactSpace S hs using 1
  ext z
  constructor
  · rintro ⟨t, ht⟩
    exact ⟨(z, t), ht, rfl⟩
  · rintro ⟨⟨w, t⟩, ht, rfl⟩
    exact ⟨t, ht⟩

theorem boundGood_closed (C : ℝ) :
    IsClosed {z : W | BoundGood C z.1 z.2.1 z.2.2} := by
  have hr : Continuous (fun z : W ↦ boundReg z.2.1 1) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).comp
      (boundReg_cont.comp continuous_snd.fst)
  have hk : Continuous (fun z : W ↦ z.2.2.val) := by fun_prop
  unfold BoundGood
  rw [ofPred_and, ofPred_and, ofPred_or, ofPred_and, ofPred_and]
  refine (isClosed_le continuous_const hr).inter (IsClosed.inter ?_
    ((IsClosed.inter (isClosed_eq hk continuous_const) (isClosed_eq hr continuous_const)).union
      (IsClosed.inter (isClosed_eq hk continuous_const) ?_)))
  · rw [ofPred_forall]
    refine isClosed_iInter fun j ↦ ?_
    rw [ofPred_forall]
    exact isClosed_iInter fun _ ↦ isClosed_le
      ((continuous_eval_const j).comp continuous_fst.snd) bound_eval_cont
  · rw [ofPred_forall]
    refine isClosed_iInter fun u ↦ ?_
    rw [ofPred_forall]
    exact isClosed_iInter fun _ ↦ bound_step_closed C u

end Asymptotics.ThinEdge
