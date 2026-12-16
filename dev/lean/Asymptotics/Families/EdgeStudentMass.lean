module

public import Asymptotics.Families.EdgeStudentLoss
public import Asymptotics.Face.StudentTUnconditional
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Unit mass for the Student edge profile

The edge scale is twice the standard Student density at zero. The even
Student kernel has half its mass on the positive half-line, so dilation
by this scale normalizes the exponential of the negative edge loss.

## Deviations

The argument works for every positive degree of freedom.
-/

@[expose] public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

noncomputable def studentScale (ν : ℝ) : ℝ :=
  2 * Gamma ((ν + 1) / 2) / (sqrt (π * ν) * Gamma (ν / 2))

theorem studentScale_pos {ν : ℝ} (hv : 0 < ν) : 0 < studentScale ν :=
  div_pos (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
    (mul_pos (sqrt_pos.mpr (by positivity)) (Gamma_pos_of_pos (by positivity)))

theorem student_mass {ν : ℝ} (hv : 0 < ν) :
    (∫ x in Ioi (0 : ℝ), exp (-((ν + 1) / 2 * log (1 + (x / studentScale ν)^2 / ν)))) = 1 := by
  let f (x : ℝ) := (1 + ν⁻¹ * x^2)^(-((ν + 1) / 2))
  have hs := studentScale_pos hv
  have hmass : (∫ x, f x) = 2 / studentScale ν := by
    have h₁ := Gamma_pos_of_pos (show 0 < (ν + 1) / 2 by positivity)
    have h₂ := Gamma_pos_of_pos (show 0 < ν / 2 by positivity)
    unfold f studentScale
    rw [Face.StudentT.student_kernel_integral (by linarith) (inv_pos.mpr hv),
      show (ν + 1) / 2 - 1 / 2 = ν / 2 by ring, div_inv_eq_mul]
    field_simp
  have hi := Integrable.of_integral_ne_zero (hmass.trans_ne (by positivity))
  have hhalf := integral_add_compl (s := Iic (0 : ℝ)) measurableSet_Iic hi
  have heven (x : ℝ) : f (-x) = f x := by simp [f]
  have hleft := integral_comp_neg_Iic (0 : ℝ) f
  simp_rw [heven, neg_zero] at hleft
  rw [compl_Iic, hleft, hmass] at hhalf
  have he (x : ℝ) :
      exp (-((ν + 1) / 2 * log (1 + (x / studentScale ν)^2 / ν))) =
        f (x * (studentScale ν)⁻¹) := by
    unfold f
    rw [rpow_def_of_pos (by positivity), ← div_eq_mul_inv, ← div_eq_inv_mul]
    congr 1
    ring
  simp_rw [he]
  rw [integral_comp_mul_right_Ioi f 0 (inv_pos.mpr hs), zero_mul, inv_inv, smul_eq_mul]
  rw [← two_mul, div_eq_mul_inv] at hhalf
  rw [mul_left_cancel₀ two_ne_zero hhalf, mul_inv_cancel₀ hs.ne']

theorem student_mono {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) :
    MonotoneOn (fun x ↦ (ν + 1) / 2 * log (1 + (x / c)^2 / ν)) (Ici (0 : ℝ)) := by
  intro x hx y _ hxy
  exact mul_le_mul_of_nonneg_left (log_le_log (by positivity)
    (add_le_add_right (div_le_div_of_nonneg_right
      (pow_le_pow_left₀ (div_nonneg hx hc.le) (div_le_div_of_nonneg_right hxy hc.le) 2)
      hv.le) 1)) (by positivity)

end Asymptotics.ThinEdge
