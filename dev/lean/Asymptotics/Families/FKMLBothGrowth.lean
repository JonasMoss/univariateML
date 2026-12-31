module

public import Asymptotics.Families.FKMLBothData
import all Asymptotics.Families.FKMLShiftGrowth
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Quadratic growth for the joint FKML shape comparison

## Deviations
Issue #114. This deterministic comparison requires the fast shape score
equation at the reference and a likelihood inequality against the trial.
The slow-shape trial is projected at the lower constraint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem both_loss_growth (s : IIDSample P unitLaw) (q : Chart)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {n : ℕ} (hn : 0 < n) (w : Ω) (u : ℕ → ℝ) (m b x y : ℝ)
    (hx : q.2.2 = -1 → 0 ≤ x)
    (hy : √(n : ℝ) * y = slowProjection q.2.1 q.2.2
      (normalizedScore s (score q.2.1 q.2.2) n w 2))
    (hu : ∑ i ∈ Finset.range n, leftScore (q.2.1 + b) q.2.2 (u i) = 0)
    (h : (∑ i ∈ Finset.range n, logAt q (s.obs i w) (stepBoth b y)) ≤
      ∑ i ∈ Finset.range n, logAt q (s.obs i w) (stepBoth m x)) :
    info q.2.1 q.2.2 2 2 / 2 * (√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 ≤
      lossBoth q (fun i ↦ s.obs i w) u n m b x - lossBoth q (fun i ↦ s.obs i w) u n b b y := by
  have hs := projection_sign (X := √(n : ℝ) * x) ht hr
    (fun h ↦ mul_nonneg (sqrt_nonneg _) (hx h)) hy
  have he := sq_sqrt (Nat.cast_nonneg n : (0 : ℝ) ≤ n)
  simp only [lossBoth, bothNet, Finset.sum_sub_distrib, ← Finset.mul_sum, hu, mul_zero, sub_zero,
    total_slow_score s _ _ hn w]
  linarith only [h, hs, congrArg (fun z ↦ z * info q.2.1 q.2.2 2 2 * x ^ 2) he,
    congrArg (fun z ↦ z * info q.2.1 q.2.2 2 2 * y ^ 2) he]

end Asymptotics.FKMLMixed
