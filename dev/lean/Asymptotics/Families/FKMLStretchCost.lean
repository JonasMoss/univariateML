module

public import Asymptotics.Families.FKMLStretchLog
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Conversion between log scale and the endpoint tangent

## Deviations
Issue #114. Scale stays within half of its true value.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

theorem stretch_log_cost {m b : ℝ} (hm : |m| ≤ 1 / 2) (hb : |b| ≤ 1 / 2) :
    |log (1 + m) - log (1 + b) - (m - b) / (1 + m)| ≤ 8 * (m ^ 2 + b ^ 2) := by
  have h : 1 / 2 ≤ 1 + m := by linarith [(abs_le.mp hm).1]
  have k : 1 / 2 ≤ 1 + b := by linarith [(abs_le.mp hb).1]
  have h₁ : 0 < 1 + m := by linarith
  have h₂ : 0 < 1 + b := by linarith
  rw [abs_of_nonneg (sub_nonneg.mpr (stretch_log_lower h₁ h₂))]
  have ha : log (1 + m) - log (1 + b) ≤ (m - b) / (1 + b) := by
    rw [← neg_sub b m, neg_div]
    linarith only [stretch_log_lower h₂ h₁]
  refine (sub_le_sub ha (le_refl _)).trans ?_
  rw [show (m - b) / (1 + b) - (m - b) / (1 + m) =
    (m - b)^2 / ((1 + m) * (1 + b)) by field_simp; ring]
  apply (div_le_div_of_nonneg_left (sq_nonneg _) (by norm_num : (0:ℝ) < 1/2 * (1/2))
    (mul_le_mul h k (by norm_num) h₁.le)).trans
  rw [div_le_iff₀ (by norm_num : (0:ℝ) < 1/2 * (1/2))]
  nlinarith [sq_nonneg (m + b)]

theorem stretch_net_bound (q : Chart) (p u m b x y : ℝ) (hm : |m| ≤ 1 / 2) (hb : |b| ≤ 1 / 2) :
    stretchNet q p u m b x - stretchNet q p u b b y -
      8 * (m ^ 2 + b ^ 2) * |scaleScore q.2.1 q.2.2 p| ≤
      FKMLRegular.residual q (stepSS m x) p - FKMLRegular.residual q (stepSS b y) p +
        |m - b| * (2 * |scaleScore q.2.1 q.2.2 u - scaleScore q.2.1 q.2.2 p|) := by
  let S := scaleScore q.2.1 q.2.2
  have hlog := stretch_log_cost hm hb
  have h₁ := le_abs_self ((log (1 + m) - log (1 + b) - (m - b) / (1 + m)) * S p)
  rw [abs_mul] at h₁
  have h₂ := h₁.trans (mul_le_mul_of_nonneg_right hlog (abs_nonneg _))
  have h₃ : |(m - b) / (1 + m)| ≤ 2 * |m - b| := by
    have h : 1 / 2 ≤ 1 + m := by linarith [(abs_le.mp hm).1]
    have ha : 0 < 1 + m := by linarith
    rw [abs_div, abs_of_pos ha, div_le_iff₀ ha]
    linarith only [mul_le_mul_of_nonneg_left h (abs_nonneg (m - b))]
  have h₄ := neg_le_abs ((m - b) / (1 + m) * (S u - S p))
  rw [abs_mul] at h₄
  have h₅ := h₄.trans (mul_le_mul_of_nonneg_right h₃ (abs_nonneg _))
  unfold S at h₂ h₅
  simp only [stretchNet, FKMLRegular.residual, stepSS_inner, sub_self, zero_div, zero_mul]
  linarith only [h₂, h₅]

end Asymptotics.FKMLMixed
