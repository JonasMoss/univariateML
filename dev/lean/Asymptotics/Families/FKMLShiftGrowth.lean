module

public import Asymptotics.Families.FKMLShiftData
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Quadratic growth for the FKML location and slow-shape comparison

## Deviations
Issue #114. This deterministic comparison requires the location score
equation at the reference and a likelihood inequality against the trial.
The slow-shape trial is projected at the lower constraint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem projection_sign {t r X Y z : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) (hx : r = -1 → 0 ≤ X)
    (hy : Y = slowProjection t r z) : 0 ≤ (X - Y) * (info t r 2 2 * Y - z) := by
  have hI : 0 < info t r 2 2 := (moments ht hr).posDef.diag_pos
  have h (he : Y = z / info t r 2 2) : 0 ≤ (X - Y) * (info t r 2 2 * Y - z) := by
    rw [he, mul_div_cancel₀ _ hI.ne', sub_self, mul_zero]
  unfold slowProjection at hy
  split at hy
  next hb =>
    rcases le_total 0 z with hz|hz
    · exact h (hy.trans (max_eq_right (div_nonneg hz hI.le)))
    rw [max_eq_left (div_nonpos_of_nonpos_of_nonneg hz hI.le)] at hy
    rw [hy, sub_zero, mul_zero, zero_sub]
    exact mul_nonneg (hx hb) (neg_nonneg.mpr hz)
  next => exact h hy

private theorem total_slow_score (s : IIDSample P unitLaw) (t r : ℝ)
    {n : ℕ} (hn : 0 < n) (w : Ω) :
    (∑ i ∈ Finset.range n, rightScore t r (s.obs i w)) =
      √(n : ℝ) * normalizedScore s (score t r) n w 2 := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let e : V := EuclideanSpace.single 2 1
  have he (v : V) : ⟪v, e⟫ = v 2 := by simp [e, EuclideanSpace.inner_single_right]
  rw [← he, normalizedScore, real_inner_smul_left, mul_inv_cancel_left₀ (sqrt_pos.mpr hn').ne',
    sum_inner]
  apply Finset.sum_congr rfl
  intro i _
  rw [he]
  simp [score]

theorem loss_growth (s : IIDSample P unitLaw) (q : Chart)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {n : ℕ} (hn : 0 < n) (w : Ω) (u : ℕ → ℝ) (m b x y : ℝ)
    (hx : q.2.2 = -1 → 0 ≤ x)
    (hy : √(n : ℝ) * y = slowProjection q.2.1 q.2.2
      (normalizedScore s (score q.2.1 q.2.2) n w 2))
    (hu : ∑ i ∈ Finset.range n, locationScore q.2.1 q.2.2 (u i) = 0)
    (h : (∑ i ∈ Finset.range n, logAt q (s.obs i w) (stepLS b y)) ≤
      ∑ i ∈ Finset.range n, logAt q (s.obs i w) (stepLS m x)) :
    info q.2.1 q.2.2 2 2 / 2 * (√(n : ℝ) * x - √(n : ℝ) * y) ^ 2 ≤
      lossLS q (fun i ↦ s.obs i w) u n m b x - lossLS q (fun i ↦ s.obs i w) u n b b y := by
  have hs := projection_sign (X := √(n : ℝ) * x) ht hr
    (fun h ↦ mul_nonneg (sqrt_nonneg _) (hx h)) hy
  have he := sq_sqrt (Nat.cast_nonneg n : (0 : ℝ) ≤ n)
  simp only [lossLS, net, Finset.sum_sub_distrib, ← Finset.mul_sum, hu, mul_zero, sub_zero,
    total_slow_score s _ _ hn w]
  linarith only [h, hs, congrArg (fun z ↦ z * info q.2.1 q.2.2 2 2 * x ^ 2) he,
    congrArg (fun z ↦ z * info q.2.1 q.2.2 2 2 * y ^ 2) he]

end Asymptotics.FKMLMixed
