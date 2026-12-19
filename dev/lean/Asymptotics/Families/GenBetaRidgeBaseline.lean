module

public import Asymptotics.Families.GenBetaRidgeScale
public import Asymptotics.Families.GenBetaRidgeLikelihood

set_option linter.style.header false

/-! # Fitting the rate on the exponential ridge

The same rate maximizes the likelihood for every power at upper shape
one. On the central window the corresponding gain agrees with the
quadratic bulk term up to the scaled logarithm remainder.

## Deviations

The exact maximum requires only a strictly positive sample sum.
The error bound controls the bulk score on the central window.
-/

@[expose] public section
open Real
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {n : ℕ} {a R δ : ℝ}

def fittedRate (x : Fin n → ℝ) := (n : ℝ) / ∑ j, x j

def baseline (x : Fin n → ℝ) := gain x 1 (fittedRate x) 1

theorem gain_one (x : Fin n → ℝ) (a l : ℝ) :
    gain x a l 1 = n * log l - l * (∑ j, x j) + ∑ j, x j := by
  simp [gain, point, partition, Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.mul_sum]

theorem fittedRate_pos (x : Fin n → ℝ) (hx : 0 < ∑ j, x j) : 0 < fittedRate x := by
  have hn : 0 < n := Nat.pos_of_ne_zero (by rintro rfl; simp at hx)
  unfold fittedRate
  positivity

theorem baseline_max (x : Fin n → ℝ) (hx : 0 < ∑ j, x j) (a l : ℝ) (hl : 0 < l) :
    gain x a l 1 ≤ baseline x := by
  have hr := fittedRate_pos x hx
  have h := log_le_sub_one_of_pos (div_pos hl hr)
  rw [log_div hl.ne' hr.ne'] at h
  have he : fittedRate x * (∑ j, x j) = n := div_mul_cancel₀ _ hx.ne'
  have he' : (n : ℝ) * (l / fittedRate x) = l * (∑ j, x j) := by
    rw [← he]
    field_simp
  rw [baseline, gain_one, gain_one, he]
  linarith only [he', mul_le_mul_of_nonneg_left h (Nat.cast_nonneg n : (0 : ℝ) ≤ n)]

theorem baseline_sum (x : Fin n → ℝ) (hn : 0 < n) :
    (∑ j, x j) = (n : ℝ) * (1 + -bulk x / sqrt n) := by
  have hp : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [bulk, ← neg_div, div_div, mul_self_sqrt hp.le]
  simp only [rateSum, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, mul_one]
  field_simp
  ring

theorem baseline_sum_pos {ρ : ℝ} (x : Fin n → ℝ) (h : Scales n a δ ρ)
    (hR : 1 ≤ R) (hs : R * δ ≤ 1 / 2) (hz : |bulk x| ≤ R / 2) :
    0 < ∑ j, x j := by
  have hp : 0 < (n : ℝ) := by exact_mod_cast h.sample
  have hv : |-bulk x| ≤ R := by rw [abs_neg]; linarith
  have hu := (scaled_small (by positivity) h.bulk hv).trans hs
  rw [baseline_sum x h.sample]
  exact mul_pos hp (by linarith [(abs_le.mp hu).1])

theorem baseline_bound (x : Fin n → ℝ) (h : Central n a δ)
    (hR : 1 ≤ R) (hs : R * δ ≤ 1 / 2) (hz : |bulk x| ≤ R / 2) :
    |baseline x - (bulk x)^2/2| ≤ 2 * R^3 * δ := by
  have hp : 0 < (n : ℝ) := by exact_mod_cast h.sample
  have hx := baseline_sum_pos x h hR hs hz
  have hv : |-bulk x| ≤ R := by rw [abs_neg]; linarith
  have he : fittedRate x = (1 + -bulk x / sqrt n)⁻¹ := by
    rw [fittedRate, baseline_sum x h.sample, ← div_div, div_self hp.ne', one_div]
  rw [baseline, gain_one, fittedRate, div_mul_cancel₀ _ hx.ne',
    ← fittedRate, he, log_inv, baseline_sum x h.sample]
  convert scaled_log h hs hv using 1
  rw [← abs_neg (_ - _)]
  congr 1
  ring

end
end Asymptotics.GenBetaRidge
end
