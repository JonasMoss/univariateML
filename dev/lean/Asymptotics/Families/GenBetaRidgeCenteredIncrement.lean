module

public import Asymptotics.Families.GenBetaRidgeIncrements
public import Asymptotics.Families.GenBetaRidgeStationary
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Centered increments of the normalized ridge kernel

Integrating the pointwise difference bound controls the contribution
of the exact score centering constants by the same half-power kernel.

## Deviations

The observations have standard exponential law. The pointwise estimate
requires positive observations and log powers at most one unit apart.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability
namespace Asymptotics.GenBetaRidge

variable {a b y : ℝ}

private theorem raw_int (ha : 0 < a) :
    Integrable (fun y ↦ kernel (a*y)) (expMeasure 1) := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  exact (memLp_of_mem_interior_integrableExpSet (kernel_exp_interior ha) 2).integrable
    (by norm_num)

theorem center_increment (ha : 0 < a) (hab : a ≤ b) (h : log b - log a ≤ 1) :
    |√b * center (1/b) - √a * center (1/a)| ≤ 3 * √a * (log b - log a) * center (2/a) := by
  have hb := ha.trans_le hab
  let d := 3 * √a * (log b - log a)
  have hi : ‖∫ y, √b * kernel (b*y) - √a * kernel (a*y) ∂expMeasure 1‖ ≤
      ∫ y, d * -kernel (a/2*y) ∂expMeasure 1 := by
    refine norm_integral_le_of_norm_le ((raw_int (half_pos ha)).neg.const_mul d) ?_
    filter_upwards [ae_pos_expMeasure 1] with y hy
    have hk : kernel (a*y/2) ≤ 0 := by
      have hz := half_pos (mul_pos ha hy)
      exact log_nonpos (sub_nonneg.mpr (exp_le_one_iff.mpr (neg_nonpos.mpr hz.le)))
        (sub_le_self _ (exp_pos _).le)
    rw [Real.norm_eq_abs, div_mul_eq_mul_div, ← abs_of_nonpos hk]
    exact normalized_increment ha hab hy h
  rw [integral_sub ((raw_int hb).const_mul _) ((raw_int ha).const_mul _),
    integral_const_mul, integral_const_mul, kernel_mean hb, kernel_mean ha, integral_const_mul,
    integral_neg, kernel_mean (half_pos ha), neg_neg, show 1 / (a / 2) = 2/a by ring,
    Real.norm_eq_abs, mul_neg, mul_neg, neg_sub_neg, abs_sub_comm] at hi
  exact hi

theorem centered_increment (ha : 0 < a) (hab : a ≤ b) (hy : 0 < y)
    (h : log b - log a ≤ 1) :
    |√b * (kernel (b*y) + center (1/b)) - √a * (kernel (a*y) + center (1/a))| ≤
      3 * √a * (log b - log a) * (|kernel (a*y/2)| + center (2/a)) := by
  rw [mul_add, mul_add, add_sub_add_comm, mul_add]
  exact (abs_add_le _ _).trans
    (add_le_add (normalized_increment ha hab hy h) (center_increment ha hab h))

theorem kernel_raw_second (ha : 0 < a) :
    (∫ y, kernel (a*y) ^ 2 ∂expMeasure 1) ≤ info / a := by
  have hs := integral_comp_mul_left_Ioi (fun x ↦ exp (-(x/a)) * kernel x ^ 2) 0 ha
  simp only [mul_div_cancel_left₀ _ ha.ne', mul_zero, smul_eq_mul] at hs
  rw [integral_expMeasure_eq_integral_Ioi one_pos]
  simp only [one_mul, smul_eq_mul]
  rw [hs, div_eq_inv_mul, ← kernel_sq_integral]
  apply mul_le_mul_of_nonneg_left _ (inv_pos.mpr ha).le
  refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity) kernel_sq_integrable ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  exact mul_le_of_le_one_left (sq_nonneg _) (exp_le_one_iff.mpr
    (neg_nonpos.mpr (div_nonneg (le_of_lt hx) ha.le)))

theorem normalized_increment_second (ha : 0 < a) (hab : a ≤ b) (h : log b - log a ≤ 1) :
    (∫ y, (√b * kernel (b*y) - √a * kernel (a*y)) ^ 2 ∂expMeasure 1) ≤
      18 * info * (log b - log a)^2 := by
  let d := 3 * √a * (log b - log a)
  have hm := memLp_of_mem_interior_integrableExpSet (kernel_exp_interior (half_pos ha)) 2
  have hi : (∫ y, (√b * kernel (b*y) - √a * kernel (a*y)) ^ 2 ∂expMeasure 1) ≤
      ∫ y, d ^ 2 * kernel (a/2*y) ^ 2 ∂expMeasure 1 := by
    refine integral_mono_of_nonneg (ae_of_all _ fun _ ↦ sq_nonneg _)
      (hm.integrable_sq.const_mul _) ?_
    filter_upwards [ae_pos_expMeasure 1] with y hy
    have he := pow_le_pow_left₀ (abs_nonneg _) (normalized_increment ha hab hy h) 2
    rw [sq_abs, mul_pow, sq_abs] at he
    rw [div_mul_eq_mul_div]
    exact he
  rw [integral_const_mul] at hi
  refine hi.trans ((mul_le_mul_of_nonneg_left (kernel_raw_second (half_pos ha))
    (sq_nonneg _)).trans_eq ?_)
  unfold d
  rw [mul_pow, mul_pow, sq_sqrt ha.le]
  field_simp
  ring

end Asymptotics.GenBetaRidge
end
