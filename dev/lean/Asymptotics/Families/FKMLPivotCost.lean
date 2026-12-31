module

public import Asymptotics.Families.FKMLPivotNet
public import Asymptotics.Families.FKMLPivotInfo
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Separating the nonlinear score correction in the mixed FKML fit

## Deviations
Issue #114. The term with the shape correction retains its sign. Its sum
is controlled by centering the reference score on the full sample.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

theorem pivot_net_bound_closed (k : Bool) {q : Chart} (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (p u m b x y : ℝ) (hm : |m| ≤ 1 / 2) (hb : |b| ≤ 1 / 2) :
    pivotNet k q p u m b x - pivotNet k q p u b b y -
      8 * (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| -
      (pivotB k q.2.1 x - pivotB k q.2.1 y) * pivotRef k q.2.1 q.2.2 p ≤
      FKMLRegular.residual q (pivotStep k q.2.1 m x) p -
      FKMLRegular.residual q (pivotStep k q.2.1 b y) p +
      |m - b| * (2 * |pivotRef k q.2.1 q.2.2 u - pivotRef k q.2.1 q.2.2 p|) := by
  let S := pivotRef k q.2.1 q.2.2
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  have he (a z : ℝ) : ⟪scoreVector q.2.1 q.2.2 p, pivotStep k q.2.1 a z⟫ =
      (pivotA k q.2.1 a + pivotB k q.2.1 z) * S p + z * pivotScore k q.2.1 q.2.2 p := by
    rw [pivotStep_decomp, inner_add_right, real_inner_smul_right, real_inner_smul_right,
      pivot_inner k ht₀]
    cases k <;> simp [S, pivotUnit, pivotRef, scaleAxisSS, locAxis, scoreVector,
      EuclideanSpace.inner_single_right]
  have hlog : |pivotA k q.2.1 m - pivotA k q.2.1 b - pivotFactor k q.2.1 m b| ≤
      8 * (m ^ 2 + b ^ 2) := by
    cases k
    · have h : pivotA false q.2.1 m - pivotA false q.2.1 b -
          pivotFactor false q.2.1 m b = 0 := by
        simp only [pivotA, pivotFactor, Bool.false_eq_true, ↓reduceIte]
        ring
      rw [h, abs_zero]
      positivity
    exact stretch_log_cost hm hb
  have h₁ := le_abs_self ((pivotA k q.2.1 m - pivotA k q.2.1 b -
    pivotFactor k q.2.1 m b) * S p)
  rw [abs_mul] at h₁
  have h₂ := h₁.trans (mul_le_mul_of_nonneg_right hlog (abs_nonneg _))
  have h₃ : |pivotFactor k q.2.1 m b| ≤ 2 * |m - b| := by
    cases k
    · simp only [pivotFactor, Bool.false_eq_true, ↓reduceIte, abs_div, abs_neg,
        abs_of_pos ht₀, div_le_iff₀ ht₀]
      linarith only [mul_le_mul_of_nonneg_left ht.1 (abs_nonneg (m - b))]
    have h : 1 / 2 ≤ 1 + m := by linarith [(abs_le.mp hm).1]
    have ha : 0 < 1 + m := by linarith
    simp only [pivotFactor, ↓reduceIte, abs_div, abs_of_pos ha, div_le_iff₀ ha]
    linarith only [mul_le_mul_of_nonneg_left h (abs_nonneg (m - b))]
  have h₄ := neg_le_abs (pivotFactor k q.2.1 m b * (S u - S p))
  rw [abs_mul] at h₄
  have h₅ := h₄.trans (mul_le_mul_of_nonneg_right h₃ (abs_nonneg _))
  have hz : pivotFactor k q.2.1 b b = 0 := by simp [pivotFactor]
  unfold S at he h₂ h₅
  simp only [pivotNet, FKMLRegular.residual, he, hz, zero_mul]
  linarith only [h₂, h₅]

theorem pivot_net_bound (k : Bool) {q : Chart} (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (p u m b x y : ℝ) (hm : |m| ≤ 1 / 2) (hb : |b| ≤ 1 / 2) :
    pivotNet k q p u m b x - pivotNet k q p u b b y -
      8 * (m ^ 2 + b ^ 2) * |pivotRef k q.2.1 q.2.2 p| -
      (pivotB k q.2.1 x - pivotB k q.2.1 y) * pivotRef k q.2.1 q.2.2 p ≤
      FKMLRegular.residual q (pivotStep k q.2.1 m x) p -
      FKMLRegular.residual q (pivotStep k q.2.1 b y) p +
      |m - b| * (2 * |pivotRef k q.2.1 q.2.2 u - pivotRef k q.2.1 q.2.2 p|) :=
  pivot_net_bound_closed k ⟨ht.1.le, ht.2⟩ p u m b x y hm hb

end Asymptotics.FKMLMixed
