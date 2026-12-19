module

public import Asymptotics.Families.GenBetaRidgeVariance
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Fourth moments of the generalized beta ridge score

The logarithmic kernel to the fourth power is integrable on the whole
positive half-line. Its decay supplies the exponential density, reducing
the integral to ordinary moments at unit power. Rescaling gives the
inverse-power bound.

## Deviations

The raw bound holds at every positive power. The bound for the centered
score is stated for powers at least one.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge

private theorem kernel_fourth_le {x : ℝ} (hx : 0 < x) :
    kernel x ^ 4 ≤ exp (-x) * (kernel x ^ 4 - kernel x ^ 3) := by
  have he : 0 < 1 - exp (-x) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_lt_zero.mpr hx))
  have hk : kernel x ≤ 0 := log_nonpos he.le (sub_le_self _ (exp_pos _).le)
  have h := mul_le_mul_of_nonneg_right (add_one_le_exp (-kernel x)) (exp_pos (kernel x)).le
  rw [← exp_add, neg_add_cancel, exp_zero, kernel, exp_log he] at h
  have hu : -kernel x ≤ exp (-x) * (1 - kernel x) := by unfold kernel; linarith
  have hv := mul_le_mul_of_nonneg_right hu (pow_nonneg (neg_nonneg.mpr hk) 3)
  linarith

theorem kernel_fourth_integrable :
    IntegrableOn (fun x ↦ kernel x ^ 4) (Ioi (0:ℝ)) := by
  have h (m : ℕ) : Integrable (fun x ↦ kernel x ^ m) (expMeasure 1) := by
    simpa only [one_mul] using
      integrable_pow_of_mem_interior_integrableExpSet (kernel_exp_interior one_pos) m
  have hi := (integrable_expMeasure_iff_integrableOn_Ioi one_pos _).mp ((h 4).sub (h 3))
  simp only [Pi.sub_apply, one_mul, smul_eq_mul] at hi
  refine hi.mono' (by apply Measurable.aestronglyMeasurable; unfold kernel; fun_prop) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  rw [Real.norm_eq_abs, abs_of_nonneg (show 0 ≤ kernel x ^ 4 by positivity)]
  exact kernel_fourth_le hx

theorem kernel_raw_fourth {a : ℝ} (ha : 0 < a) :
    (∫ y, kernel (a*y) ^ 4 ∂expMeasure 1) ≤ (∫ x in Ioi (0:ℝ), kernel x ^ 4) / a := by
  have hs := integral_comp_mul_left_Ioi (fun x ↦ exp (-(x/a)) * kernel x ^ 4) 0 ha
  simp only [mul_div_cancel_left₀ _ ha.ne', mul_zero, smul_eq_mul] at hs
  rw [integral_expMeasure_eq_integral_Ioi one_pos]
  simp only [one_mul, smul_eq_mul]
  rw [hs, div_eq_inv_mul]
  apply mul_le_mul_of_nonneg_left _ (inv_pos.mpr ha).le
  refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity) kernel_fourth_integrable ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact mul_le_of_le_one_left (by positivity) (exp_le_one_iff.mpr
    (neg_nonpos.mpr (div_nonneg (le_of_lt hx) ha.le)))

theorem kernel_memLp_four {a : ℝ} (ha : 0 < a) :
    MemLp (fun y ↦ kernel (a*y) + center (1/a)) 4 (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  exact (memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 4).add (memLp_const _)

private theorem fourth_add_le (x y : ℝ) : (x+y)^4 ≤ 8 * (x^4+y^4) := by
  have h : 0 ≤ (x-y)^2 * (2*(x^2+y^2) + 5*(x+y)^2) := by positivity
  linarith

theorem kernel_fourth :
    ∃ C : ℝ, 0 < C ∧ ∀ a : ℝ, 1 ≤ a →
      (∫ y, (kernel (a*y) + center (1/a)) ^ 4 ∂expMeasure 1) ≤ C / a := by
  let _ := isProbabilityMeasure_expMeasure (show (0:ℝ) < 1 by norm_num)
  let B := ∫ x in Ioi (0:ℝ), kernel x ^ 4
  have hB : 0 ≤ B := integral_nonneg fun _ ↦ by positivity
  refine ⟨8 * (B + (deriv psi 1)^4) + 1, by positivity, ?_⟩
  intro a ha
  have hp := one_pos.trans_le ha
  have hc : center (1/a)^4 ≤ (deriv psi 1)^4 / a := by
    refine (pow_le_pow_left₀ (center_bounds hp).1 (center_bounds hp).2 4).trans ?_
    rw [div_pow]
    exact div_le_div_of_nonneg_left (by positivity) hp (le_self_pow₀ ha (by decide))
  have hi := integrable_pow_of_mem_interior_integrableExpSet (kernel_exp_interior hp) 4
  calc
    _ ≤ ∫ y, 8 * (kernel (a*y)^4 + center (1/a)^4) ∂expMeasure 1 := by
      refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity)
        ((hi.add (integrable_const _)).const_mul _) (ae_of_all _ fun _ ↦ fourth_add_le _ _)
    _ = 8 * ((∫ y, kernel (a*y)^4 ∂expMeasure 1) + center (1/a)^4) := by
      rw [integral_const_mul, integral_add hi (integrable_const _)]
      simp
    _ ≤ 8 * (B / a + (deriv psi 1)^4 / a) := by
      exact mul_le_mul_of_nonneg_left (add_le_add (kernel_raw_fourth hp) hc) (by norm_num)
    _ ≤ _ := by
      rw [← add_div, ← mul_div_assoc]
      exact div_le_div_of_nonneg_right (by linarith) hp.le

end Asymptotics.GenBetaRidge
end
