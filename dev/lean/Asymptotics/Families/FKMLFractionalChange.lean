module

public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
public import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Tactic

set_option linter.style.header false

/-! # Changes in the fractional endpoint remainder

Integrating a power envelope for the derivative gives a reciprocal
increment with a prefactor evaluated at the smaller gap. Splitting at
a fixed cutoff leaves the original gap in the regular term.

## Deviations

This is a single observation estimate conditional on a derivative bound.
-/

public section

open Set Real

namespace Asymptotics.FKMLFractional

private theorem ordered_change {R : ℝ → ℝ} {C η a b : ℝ}
    (hC : 0 ≤ C) (hη : 0 < η) (h1 : η < 1) (ha : 0 < a) (hab : a ≤ b)
    (hd : ∀ v ∈ Icc a b, DifferentiableAt ℝ R v)
    (hb : ∀ v ∈ Icc a b, |deriv R v| ≤ C * v ^ (η - 2)) :
    |R b - R a| ≤ C / (1 - η) * a ^ η * |a⁻¹ - b⁻¹| := by
  have hb0 := ha.trans_le hab
  let B (v : ℝ) := C / (1 - η) * (a ^ (η - 1) - v ^ (η - 1))
  have hB (v : ℝ) (hv : v ∈ Icc a b) : HasDerivAt B (C * v ^ (η - 2)) v := by
    have h := ((Real.hasDerivAt_rpow_const (x := v) (p := η - 1)
      (.inl (ha.trans_le hv.1).ne')).const_sub (a ^ (η - 1))).const_mul (C / (1 - η))
    rw [show η - 1 - 1 = η - 2 by ring] at h
    convert h using 1
    field_simp
    ring
  have hbound : |R b - R a| ≤ B b := by
    rw [← Real.norm_eq_abs]
    exact image_norm_le_of_norm_deriv_right_le_deriv_boundary'
      (f := fun v ↦ R v - R a) (f' := deriv R) (B' := fun v ↦ C * v ^ (η - 2))
      (fun v hv ↦ ((hd v hv).hasDerivAt.sub_const _).continuousAt.continuousWithinAt)
      (fun v hv ↦ ((hd v (Ico_subset_Icc_self hv)).hasDerivAt.sub_const _).hasDerivWithinAt)
      (by simp [B]) (fun v hv ↦ (hB v hv).continuousAt.continuousWithinAt)
      (fun v hv ↦ (hB v (Ico_subset_Icc_self hv)).hasDerivWithinAt)
      (fun v hv ↦ by simpa using hb v (Ico_subset_Icc_self hv)) (right_mem_Icc.mpr hab)
  refine hbound.trans ?_
  unfold B
  rw [mul_assoc, Real.rpow_sub_one ha.ne', Real.rpow_sub_one hb0.ne']
  apply mul_le_mul_of_nonneg_left _ (div_nonneg hC (sub_nonneg.mpr h1.le))
  calc
    _ ≤ a ^ η / a - a ^ η / b :=
      sub_le_sub_left (div_le_div_of_nonneg_right (Real.rpow_le_rpow ha.le hab hη.le) hb0.le) _
    _ = a ^ η * (a⁻¹ - b⁻¹) := by ring
    _ ≤ _ := mul_le_mul_of_nonneg_left (le_abs_self _) (by positivity)

/-- Control a score remainder by a small reciprocal term and an integrable regular term. -/
theorem remainder_change {R : ℝ → ℝ} {C η δ x y : ℝ}
    (hC : 0 ≤ C) (hη : 0 < η) (h1 : η < 1) (hδ : 0 < δ) (hx : 0 < x) (hy : 0 < y)
    (hd : ∀ v ∈ Set.uIcc x y, DifferentiableAt ℝ R v)
    (hb : ∀ v ∈ Set.uIcc x y, |deriv R v| ≤ C * v ^ (η - 2)) :
    |R x - R y| ≤ C / (1 - η) * δ ^ η * |x⁻¹ - y⁻¹| +
      C / (1 - η) * δ ^ (η - 1) * |x - y| / y := by
  have hc := div_nonneg hC (sub_nonneg.mpr h1.le)
  have hu : |R x - R y| ≤ C / (1 - η) * x ^ η * |x⁻¹ - y⁻¹| := by
    rcases le_total x y with h | h
    · rw [uIcc_of_le h] at hd hb
      rw [abs_sub_comm (R x)]
      exact ordered_change hC hη h1 hx h hd hb
    · rw [uIcc_of_ge h] at hd hb
      rw [abs_sub_comm x⁻¹]
      refine (ordered_change hC hη h1 hy h hd hb).trans ?_
      gcongr
  refine hu.trans ?_
  rcases le_total x δ with h | h
  · apply le_add_of_le_of_nonneg _ (by positivity)
    gcongr
  · apply le_add_of_nonneg_of_le (by positivity)
    have hi : |x⁻¹ - y⁻¹| = |x - y| / (x * y) := by
      rw [show x⁻¹ - y⁻¹ = (y - x) / (x * y) by field_simp, abs_div,
        abs_of_pos (mul_pos hx hy), abs_sub_comm]
    rw [hi]
    calc
      _ = C / (1 - η) * x ^ (η - 1) * |x - y| / y := by
        rw [Real.rpow_sub_one hx.ne']
        ring
      _ ≤ _ := by
        have hm := Real.rpow_le_rpow_of_nonpos hδ h (sub_nonpos.mpr h1.le)
        gcongr

end Asymptotics.FKMLFractional
