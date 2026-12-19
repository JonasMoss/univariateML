module

public import Asymptotics.Families.GenBetaRidgeRow
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # Stationary covariance comparison for the generalized beta scan

After scaling the kernels to have unit Lebesgue norm, passing to
exponential sampling and then centering both decrease the squared
norm of every linear combination. Comparing sums and differences
therefore controls the off-diagonal errors by the variance losses.

## Deviations

This is a deterministic bound on second moments for positive powers.
It does not assert a distributional approximation.
-/

public section
open Real Set MeasureTheory ProbabilityTheory TauCeti.Probability
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {a b : ℝ}

private def raw (a y : ℝ) := sqrt a * kernel (a * y) / sqrt info

private theorem raw_corr (ha : 0 < a) (hb : 0 < b) :
    (∫ y in Ioi (0 : ℝ), raw a y * raw b y) = corr (log b - log a) := by
  have he {p : ℝ} (hp : 0 < p) (v : ℝ) :
      stationary (v + log p) = exp (v / 2) * raw p (exp v) := by
    have hh : exp (log p / 2) = sqrt p := by
      rw [← sqrt_sq (exp_pos (log p / 2)).le, sq, ← exp_add, add_halves, exp_log hp]
    rw [stationary, exp_add, exp_log hp, add_div, exp_add, hh, mul_comm _ p, raw]
    ring
  rw [← integral_comp_exp (fun y ↦ raw a y * raw b y), ← stationary_cov]
  refine integral_congr_ae (ae_of_all _ fun v ↦ ?_)
  dsimp only
  rw [he ha, he hb, mul_mul_mul_comm, ← exp_add, add_halves, smul_eq_mul]

private theorem raw_sq (ha : 0 < a) :
    (∫ y in Ioi (0 : ℝ), raw a y ^ 2) = 1 := by
  simpa only [sq, sub_self, corr_zero] using raw_corr ha ha

private theorem raw_lp (ha : 0 < a) :
    MemLp (raw a) 2 (volume.restrict (Ioi (0 : ℝ))) := by
  have hm : Measurable (raw a) := by unfold raw kernel; fun_prop
  apply (memLp_two_iff_integrable_sq hm.aestronglyMeasurable).mpr
  by_contra h
  exact one_ne_zero ((raw_sq ha).symm.trans (integral_undef h))

private theorem centered_le {F G : ℝ → ℝ} {c : ℝ}
    (hf : MemLp F 2 (expMeasure 1)) (hm : (∫ y, F y ∂expMeasure 1) = 0)
    (hg : MemLp G 2 (volume.restrict (Ioi (0 : ℝ))))
    (he : ∀ y, G y = F y + c) :
    (∫ y, F y ^ 2 ∂expMeasure 1) ≤ ∫ y in Ioi (0 : ℝ), G y ^ 2 := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  have h : MemLp G 2 (expMeasure 1) := by
    simpa only [Pi.add_def, funext he] using hf.add (memLp_const c)
  calc
    _ ≤ ∫ y, G y ^ 2 ∂expMeasure 1 := by
      have hi := (hf.integrable (by norm_num)).const_mul (2 * c)
      have he' (y : ℝ) : G y ^ 2 = F y ^ 2 + 2 * c * F y + c ^ 2 := by rw [he]; ring
      simp_rw [he']
      have hi' := hf.integrable_sq.add hi
      simp only [Pi.add_def] at hi'
      rw [integral_add hi' (integrable_const _),
        integral_add hf.integrable_sq hi, integral_const_mul, hm, integral_const]
      simp [sq_nonneg]
    _ ≤ _ := by
      rw [integral_expMeasure_eq_integral_Ioi one_pos]
      refine integral_mono_ae
        ((integrable_expMeasure_iff_integrableOn_Ioi one_pos _).mp h.integrable_sq)
        hg.integrable_sq ?_
      filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
      simp only [smul_eq_mul, one_mul]
      exact mul_le_of_le_one_left (sq_nonneg _) (exp_le_one_iff.mpr (neg_nonpos.mpr (le_of_lt hy)))

private theorem sq_sum {F G : ℝ → ℝ} {μ : Measure ℝ} (hf : MemLp F 2 μ)
    (hg : MemLp G 2 μ) (t : ℝ) :
    (∫ y, (F y + t * G y) ^ 2 ∂μ) =
      (∫ y, F y ^ 2 ∂μ) + 2 * t * (∫ y, F y * G y ∂μ) + t ^ 2 * (∫ y, G y ^ 2 ∂μ) := by
  have hi := (hf.integrable_mul hg).const_mul (2 * t)
  have hi' := hf.integrable_sq.add hi
  simp only [Pi.add_def, Pi.mul_apply] at hi hi'
  have he (y : ℝ) : (F y + t * G y)^2 =
      F y ^ 2 + 2 * t * (F y * G y) + t ^ 2 * G y ^ 2 := by ring
  simp_rw [he]
  rw [integral_add hi' (hg.integrable_sq.const_mul _), integral_add hf.integrable_sq hi,
    integral_const_mul, integral_const_mul]

private theorem score_lp (ha : 0 < a) : MemLp (scoreOne a) 2 (expMeasure 1) := by
  unfold scoreOne
  simp only [div_eq_mul_inv]
  exact ((kernel_memLp ha).const_mul _).mul_const _

private theorem score_mean (ha : 0 < a) : (∫ y, scoreOne a y ∂expMeasure 1) = 0 := by
  simp only [scoreOne, integral_div, integral_const_mul, kernel_centered ha, mul_zero, zero_div]

private theorem score_sq_lower (ha : 0 < a) :
    1 - 3 / (2 * a) ≤ ∫ y, scoreOne a y ^ 2 ∂expMeasure 1 := by
  have hi := info_pos
  simp only [scoreOne, div_pow, mul_pow, sq_sqrt hi.le, sq_sqrt ha.le,
    integral_div, integral_const_mul]
  rw [le_div_iff₀ hi]
  have h := (abs_le.mp (kernel_variance_bound ha)).1
  rw [mul_comm (3:ℝ) info, mul_div_assoc] at h
  linarith

private theorem loss (ha : 0 < a) (hb : 0 < b) (t : ℝ) :
    (∫ y, scoreOne a y ^ 2 ∂expMeasure 1) +
      2 * t * (∫ y, scoreOne a y * scoreOne b y ∂expMeasure 1) +
      t ^ 2 * (∫ y, scoreOne b y ^ 2 ∂expMeasure 1) ≤
      1 + 2 * t * corr (log b - log a) + t ^ 2 * 1 := by
  let _ := isProbabilityMeasure_expMeasure (show (0 : ℝ) < 1 by norm_num)
  rw [← sq_sum (score_lp ha) (score_lp hb) t]
  have he := sq_sum (raw_lp ha) (raw_lp hb) t
  rw [raw_sq ha, raw_sq hb, raw_corr ha hb] at he
  rw [← he]
  have hf := (score_lp ha).add ((score_lp hb).const_mul t)
  have hg := (raw_lp ha).add ((raw_lp hb).const_mul t)
  simp only [Pi.add_def] at hf hg
  refine centered_le (c := -(sqrt a * center (1 / a) + t * sqrt b * center (1 / b)) / sqrt info)
    hf ?_ hg ?_
  · rw [integral_add ((score_lp ha).integrable (by norm_num))
      (((score_lp hb).integrable (by norm_num)).const_mul t),
      integral_const_mul, score_mean ha, score_mean hb, mul_zero, add_zero]
  intro y
  simp only [raw, scoreOne]
  ring

/-- Entrywise error from replacing the scan covariance by its stationary limit.
Both powers may vary, and no bound on their ratio is required. -/
theorem score_covariance (ha : 0 < a) (hb : 0 < b) :
    |(∫ y, scoreOne a y * scoreOne b y ∂expMeasure 1) - corr (log b - log a)| ≤
      3 / (2 * min a b) := by
  have hm := lt_min ha hb
  have h₁ : 3 / (2 * a) ≤ 3 / (2 * min a b) :=
    div_le_div_of_nonneg_left (by norm_num) (by positivity)
      (mul_le_mul_of_nonneg_left (min_le_left _ _) (by norm_num))
  have h₂ : 3 / (2 * b) ≤ 3 / (2 * min a b) :=
    div_le_div_of_nonneg_left (by norm_num) (by positivity)
      (mul_le_mul_of_nonneg_left (min_le_right _ _) (by norm_num))
  rw [abs_le]
  constructor
  · linarith [loss ha hb (-1), score_sq_lower ha, score_sq_lower hb]
  · linarith [loss ha hb 1, score_sq_lower ha, score_sq_lower hb]

end
end Asymptotics.GenBetaRidge
end
