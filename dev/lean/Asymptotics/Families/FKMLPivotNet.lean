module

public import Asymptotics.Families.FKMLPivotBasic
public import Asymptotics.Families.FKMLPivotWeak
public import Asymptotics.Families.FKMLStretchCost
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Endpoint and shape tangents for mixed FKML fits

## Deviations
Issue #114. The fast shape varies in the interior. The normalized endpoint
shift is additive in units of the true scale divided by the fast shape.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

def pivotNet (k : Bool) (q : Chart) (p u m b x : ℝ) :=
  logAt q p (pivotStep k q.2.1 m x) - logAt q p (pivotStep k q.2.1 b 0) -
    pivotFactor k q.2.1 m b * pivotRef k q.2.1 q.2.2 u - x * pivotScore k q.2.1 q.2.2 p

def pivotA (k : Bool) (t m : ℝ) := if k then log (1 + m) else -m / t

def pivotB (k : Bool) (t x : ℝ) :=
  if k then log (1 + x / t) - x / t else 1 / (t + x) - 1 / t + x / t ^ 2

def pivotUnit (k : Bool) := if k then scaleAxisSS else locAxis

variable {t m x : ℝ}

theorem pivotB_bound_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hx : |x| ≤ 1 / 4) :
    |pivotB k t x| ≤ 16 * x ^ 2 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ha : 1 / 4 ≤ t + x := by linarith [ht.1, (abs_le.mp hx).1]
  have ha₀ : 0 < t + x := by linarith
  have ht' : 1 / 4 ≤ t ^ 2 := by nlinarith [ht.1]
  cases k
  · simp only [pivotB, Bool.false_eq_true, ↓reduceIte]
    rw [show 1 / (t + x) - 1 / t + x / t ^ 2 = x ^ 2 / ((t + x) * t ^ 2) by
      field_simp; ring, abs_of_nonneg (by positivity : 0 ≤ x ^ 2 / ((t + x) * t ^ 2)),
      div_le_iff₀ (by positivity)]
    linarith only [mul_le_mul_of_nonneg_left (mul_le_mul ha ht' (by norm_num) ha₀.le)
      (sq_nonneg x)]
  have hg : 0 < 1 + x / t := by field_simp; linarith
  have hh := stretch_log_lower hg (show (0 : ℝ) < 1 + 0 by norm_num)
  simp only [sub_zero, add_zero, log_one] at hh
  simp only [pivotB, ↓reduceIte]
  rw [abs_of_nonpos (by linarith [log_le_sub_one_of_pos hg] :
    log (1 + x / t) - x / t ≤ 0)]
  have heq : x / t - x / t / (1 + x / t) = x ^ 2 / ((t + x) * t) := by field_simp; ring
  have hh' : x ^ 2 / ((t + x) * t) ≤ 16 * x ^ 2 := by
    rw [div_le_iff₀ (by positivity)]
    linarith only [mul_le_mul_of_nonneg_left (mul_le_mul ha ht.1 (by norm_num) ha₀.le)
      (sq_nonneg x), sq_nonneg x]
  linarith only [hh, heq, hh']

theorem pivotB_bound (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hx : |x| ≤ 1 / 4) :
    |pivotB k t x| ≤ 16 * x ^ 2 :=
  pivotB_bound_closed k ⟨ht.1.le, ht.2⟩ hx

theorem pivotA_bound_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : |m| ≤ 1 / 4) :
    |pivotA k t m| ≤ 2 * |m| := by
  cases k
  · have ht₀ : 0 < t := by linarith [ht.1]
    simp only [pivotA, Bool.false_eq_true, ↓reduceIte, abs_div, abs_neg, abs_of_pos ht₀]
    rw [div_le_iff₀ ht₀]
    linarith only [mul_le_mul_of_nonneg_left ht.1 (abs_nonneg m)]
  exact stretch_log_bound (by linarith)

theorem pivotA_bound (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : |m| ≤ 1 / 4) :
    |pivotA k t m| ≤ 2 * |m| :=
  pivotA_bound_closed k ⟨ht.1.le, ht.2⟩ hm

theorem pivotStep_decomp (k : Bool) (t m x : ℝ) :
    pivotStep k t m x = (pivotA k t m + pivotB k t x) • pivotUnit k + x • pivotAxis k t := by
  cases k <;> simp only [pivotStep, pivotAxis, pivotUnit, pivotA, pivotB, Bool.false_eq_true,
    ↓reduceIte, div_eq_mul_inv] <;> module

theorem pivotStep_sub (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : |m| ≤ 1 / 4)
    (hx : |x| ≤ 1 / 4) :
    ‖pivotStep k t m x - x • pivotAxis k t‖ ≤ 10 * |m| + 16 * x ^ 2 := by
  have he : ‖pivotUnit k‖ = 1 := by cases k <;> simp [pivotUnit, scaleAxisSS, locAxis]
  rw [pivotStep_decomp, add_sub_cancel_right, norm_smul, he, mul_one, norm_eq_abs]
  linarith only [abs_add_le (pivotA k t m) (pivotB k t x), pivotA_bound k ht hm,
    pivotB_bound k ht hx, abs_nonneg m]

theorem pivotStep_norm (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : |m| ≤ 1 / 4)
    (hx : |x| ≤ 1 / 4) :
    ‖pivotStep k t m x‖ ≤ 10 * (|m| + |x|) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hv : ‖pivotAxis k t‖ ≤ 5 := by
    cases k
    · unfold pivotAxis
      simp only [Bool.false_eq_true, ↓reduceIte]
      refine (norm_add_le _ _).trans ?_
      simp [locAxis, fastAxisBoth, norm_smul]
      have hi : (t ^ 2)⁻¹ ≤ 4 := (inv_le_iff_one_le_mul₀ (by positivity)).mpr
        (by nlinarith [ht.1])
      linarith
    simp only [pivotAxis, ↓reduceIte]
    refine (norm_add_le _ _).trans ?_
    simp [scaleAxisSS, fastAxisBoth, norm_smul, abs_of_pos ht₀]
    have hi : t⁻¹ ≤ 2 := (inv_le_iff_one_le_mul₀ ht₀).mpr (by linarith [ht.1])
    linarith
  have h := norm_le_norm_sub_add (pivotStep k t m x) (x • pivotAxis k t)
  rw [norm_smul, norm_eq_abs] at h
  have h₁ := mul_le_mul_of_nonneg_left hx (abs_nonneg x)
  rw [← sq, sq_abs] at h₁
  linarith only [h, pivotStep_sub k ht hm hx, h₁, mul_le_mul_of_nonneg_left hv (abs_nonneg x),
    abs_nonneg x]

end Asymptotics.FKMLMixed
