module

public import Asymptotics.Families.FKMLPivotData
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Growth against the projected fast-shape trial

## Deviations
Issue #114. This deterministic inequality requires the reference score
equation and a likelihood comparison. The fast shape is interior.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem total_pivot_score (s : IIDSample P unitLaw) (k : Bool) (t r : ℝ)
    {n : ℕ} (hn : 0 < n) (w : Ω) :
    (∑ i ∈ Finset.range n, pivotScore k t r (s.obs i w)) =
      √(n : ℝ) * ⟪normalizedScore s (score t r) n w, pivotVector k t⟫ := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  rw [normalizedScore, real_inner_smul_left, mul_inv_cancel_left₀ (sqrt_pos.mpr hn').ne',
    sum_inner]
  rfl

theorem pivot_loss_growth (s : IIDSample P unitLaw) (k : Bool) (q : Chart)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {n : ℕ} (hn : 0 < n) (w : Ω) (u : ℕ → ℝ) (m b x y : ℝ)
    (hy : √(n : ℝ) * y = ⟪normalizedScore s (score q.2.1 q.2.2) n w, pivotVector k q.2.1⟫ /
      pivotInfo k q.2.1 q.2.2)
    (hu : ∑ i ∈ Finset.range n, pivotRef k q.2.1 q.2.2 (u i) = 0)
    (h : (∑ i ∈ Finset.range n, logAt q (s.obs i w) (pivotStep k q.2.1 b y)) ≤
      ∑ i ∈ Finset.range n, logAt q (s.obs i w) (pivotStep k q.2.1 m x)) :
    pivotInfo k q.2.1 q.2.2 / 2 * (√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 ≤
      pivotLoss k q (fun i ↦ s.obs i w) u n m b x -
        pivotLoss k q (fun i ↦ s.obs i w) u n b b y := by
  have he := sq_sqrt (Nat.cast_nonneg n : (0 : ℝ) ≤ n)
  have hs := (eq_div_iff (pivotInfo_pos k ht hr).ne').mp hy
  simp only [pivotLoss, pivotNet, Finset.sum_sub_distrib, ← Finset.mul_sum, hu, mul_zero, sub_zero,
    total_pivot_score s _ _ _ hn w, ← hs]
  linarith only [h, congrArg (fun z ↦ z * pivotInfo k q.2.1 q.2.2 * x ^ 2) he,
    congrArg (fun z ↦ z * pivotInfo k q.2.1 q.2.2 * y ^ 2) he]

end Asymptotics.FKMLMixed
