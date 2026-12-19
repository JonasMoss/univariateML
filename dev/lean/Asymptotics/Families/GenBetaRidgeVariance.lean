module

public import Asymptotics.Families.GenBetaRidgeInformation
public import Asymptotics.Families.GenBetaRidgeScore
import all Asymptotics.Families.GenBetaRidgeInformation
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Quantitative centering and information on the generalized beta ridge

The reciprocal square series for trigamma controls both the mean and
the variance of the translated kernel. A termwise Taylor remainder gives
a relative variance error bounded by three halves of the inverse power.

## Deviations

These inequalities hold for every positive power.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability

namespace Asymptotics.GenBetaRidge
open UnivariateML.MC2TrigammaIntegral (summable_shifted_inv_pow)

theorem center_bounds_at {p : ℝ} (hp : 0 < p) :
    0 ≤ center p ∧ center p ≤ deriv psi 1 * p := by
  obtain ⟨t, ht, he⟩ := exists_deriv_eq_slope psi (show 1 < 1+p by linarith)
    (fun x hx ↦ (psi_deriv_series (one_pos.trans_le hx.1)).continuousAt.continuousWithinAt)
    (fun x hx ↦ (psi_deriv_series (one_pos.trans hx.1)).differentiableAt.differentiableWithinAt)
  rw [add_sub_cancel_left, eq_div_iff hp.ne'] at he
  have htp := one_pos.trans ht.1
  rw [center, ← he, (psi_deriv_series htp).deriv, (psi_deriv_series one_pos).deriv]
  refine ⟨mul_nonneg (tsum_nonneg fun _ ↦ by positivity) hp.le, mul_le_mul_of_nonneg_right ?_ hp.le⟩
  refine (summable_shifted_inv_pow htp (k := 2) (by decide)).tsum_le_tsum ?_
    (summable_shifted_inv_pow one_pos (by decide))
  intro j
  exact div_le_div_of_nonneg_left zero_le_one (by positivity)
    (pow_le_pow_left₀ (by positivity) (by linarith [ht.1]) _)

theorem center_bounds {a : ℝ} (ha : 0 < a) :
    0 ≤ center (1/a) ∧ center (1/a) ≤ deriv psi 1 / a := by
  simpa only [mul_one_div] using center_bounds_at (one_div_pos.mpr ha)

private theorem reciprocal_error {x p : ℝ} (hx : 1 ≤ x) (hp : 0 < p) :
    0 ≤ 2 * (1/x^3) - (1/x^2 - 1/(x+p)^2)/p ∧
    2 * (1/x^3) - (1/x^2 - 1/(x+p)^2)/p ≤ 3*p * (1/x^3) := by
  have hx' := one_pos.trans_le hx
  rw [show 2 * (1/x^3) - (1/x^2 - 1/(x+p)^2)/p = p*(3*x+2*p)/(x^3*(x+p)^2) by
    field_simp
    ring]
  refine ⟨by positivity, ?_⟩
  field_simp
  nlinarith [mul_nonneg (sub_nonneg.mpr hx) hp.le]

/-- The scaled variance approaches the information with a relative error of order
the inverse power. -/
theorem kernel_variance_bound {a : ℝ} (ha : 0 < a) :
    |a * (∫ y, (kernel (a*y) + center (1/a))^2 ∂expMeasure 1) - info| ≤
      3 * info / (2 * a) := by
  let p := 1/a
  have hp : 0 < p := one_div_pos.mpr ha
  have h0 := summable_shifted_inv_pow one_pos (k := 2) (by decide)
  have h1 := summable_shifted_inv_pow (add_pos one_pos hp) (k := 2) (by decide)
  have h3 := summable_shifted_inv_pow one_pos (k := 3) (by decide)
  have hi : info = 2 * ∑' j : ℕ, 1 / (1+(j:ℝ))^3 := by
    rw [info, (psi_second_series one_pos).deriv, neg_mul, neg_neg]
  let D (j : ℕ) := 2 * (1/(1+(j:ℝ))^3) - a * (1/(1+(j:ℝ))^2 - 1/(1+p+(j:ℝ))^2)
  have h (j : ℕ) : 0 ≤ D j ∧ D j ≤ 3*p * (1/(1+(j:ℝ))^3) := by
    have h := reciprocal_error (show 1 ≤ 1+(j:ℝ) by simp) hp
    rw [add_right_comm (1:ℝ) (j:ℝ) p] at h
    simpa only [p, D, div_div_eq_mul_div, div_one, mul_comm a] using h
  have he : ∑' j, D j = info - a*(deriv psi 1 - deriv psi (1+p)) := by
    rw [hi, (psi_deriv_series one_pos).deriv, (psi_deriv_series (add_pos one_pos hp)).deriv,
      ← h0.tsum_sub h1, ← tsum_mul_left, ← tsum_mul_left,
      ← (h3.mul_left 2).tsum_sub ((h0.sub h1).mul_left a)]
  rw [kernel_second ha, abs_sub_comm, ← he, abs_of_nonneg (tsum_nonneg fun j ↦ (h j).1)]
  calc
    _ ≤ ∑' j : ℕ, 3*p * (1/(1+(j:ℝ))^3) :=
      ((h3.mul_left 2).sub ((h0.sub h1).mul_left a)).tsum_le_tsum
        (fun j ↦ (h j).2) (h3.mul_left (3*p))
    _ = _ := by rw [tsum_mul_left, hi]; unfold p; ring

end Asymptotics.GenBetaRidge
end
