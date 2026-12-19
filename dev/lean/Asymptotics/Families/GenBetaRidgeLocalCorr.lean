module

public import Asymptotics.Families.GenBetaRidgeDerivative
import Asymptotics.Families.GenBetaRidgeIncrements
import all Asymptotics.Families.GenBetaRidgeStationary
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Deriv

set_option linter.style.header false

/-! # Local correlation of the stationary ridge score

A square-integrable envelope controls translated difference quotients.
Their integrated squares recover the correlation deficit, so the local
quadratic coefficient is exactly half the squared derivative norm.

## Deviations

These conclusions concern the deterministic covariance kernel only.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

private def quotient (t v : ℝ) := (stationary (v + t) - stationary v) / t

private theorem quotient_le {t : ℝ} (ht : 0 < t) (ht' : t ≤ 1) (v : ℝ) :
    (quotient t v)^2 ≤ 18 * stationary (v + -log 2)^2 := by
  have h := normalized_increment (exp_pos v) (exp_le_exp.mpr
    (show v ≤ v+t by linarith)) one_pos (by simpa using ht')
  rw [log_exp, log_exp, add_sub_cancel_left, mul_one, mul_one] at h
  have hh := pow_le_pow_left₀ (abs_nonneg _) h 2
  rw [sq_abs, mul_pow, mul_pow, mul_pow, sq_sqrt (exp_pos v).le, sq_abs] at hh
  have hi := info_pos
  unfold quotient stationary
  rw [← sub_div, div_pow, div_pow, sq_sqrt hi.le, exp_half, exp_half,
    div_pow, mul_pow, sq_sqrt hi.le, exp_half, sq_sqrt (exp_pos _).le,
    exp_add v (-log 2), exp_neg, exp_log (by norm_num : (0:ℝ) < 2)]
  rw [← div_eq_mul_inv]
  field_simp
  linarith only [hh]

private theorem quotient_limit :
    Tendsto (fun t ↦ ∫ v, (quotient t v)^2) (𝓝[>] 0)
      (𝓝 (∫ v, (deriv stationary v)^2)) := by
  apply tendsto_integral_filter_of_dominated_convergence
    (fun v ↦ 18 * stationary (v + -log 2)^2)
  · filter_upwards with t
    apply Measurable.aestronglyMeasurable
    have hs := stationary_differentiable.continuous.measurable
    unfold quotient
    fun_prop
  · filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds
      (Iio_mem_nhds (show (0 : ℝ) < 1 by norm_num))] with t ht ht'
    apply ae_of_all
    intro v
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    exact quotient_le ht (le_of_lt ht') v
  · exact (shifted_memLp (-log 2)).integrable_sq.const_mul _
  apply ae_of_all
  intro v
  apply Tendsto.pow
  simpa [quotient, smul_eq_mul, div_eq_mul_inv, mul_comm] using
    (stationary_differentiable v).hasDerivAt.tendsto_slope_zero_right

theorem corr_deficit (t : ℝ) :
    (∫ v, (stationary (v + t) - stationary v)^2) = 2 * (1 - corr t) := by
  have hi := stationary_memLp.integrable_sq
  have hj := (shifted_memLp t).integrable_sq
  have hh : Integrable (fun v ↦ stationary v * stationary (v + t)) :=
    stationary_memLp.integrable_mul (shifted_memLp t)
  have he := hj.add hi
  simp only [Pi.add_def] at he
  have hp (v : ℝ) : (stationary (v+t) - stationary v)^2 =
      stationary (v+t)^2 + stationary v ^ 2 - 2 * (stationary v * stationary (v+t)) := by
    ring
  simp_rw [hp]
  rw [integral_sub he (hh.const_mul _), integral_add hj hi, integral_const_mul,
    shifted_unit, stationary_sq_integral, corr]
  ring

theorem corr_local :
    Tendsto (fun t : ℝ ↦ (1 - corr t) / t ^ 2) (𝓝[≠] 0)
      (𝓝 ((2 * deriv psi 1 / info - 5 / 4) / 2)) := by
  have habs : Tendsto (fun t : ℝ ↦ |t|) (𝓝[≠] 0) (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_, ?_⟩
    · simpa using ((continuous_abs.tendsto (0:ℝ)).mono_left
        (nhdsWithin_le_nhds (s := ({0}:Set ℝ)ᶜ)))
    filter_upwards [self_mem_nhdsWithin] with t ht
    exact abs_pos.mpr ht
  rw [← stationary_deriv_integral]
  refine ((quotient_limit.comp habs).div_const 2).congr fun t ↦ ?_
  simp only [Function.comp_apply, quotient, div_pow, integral_div, corr_deficit, sq_abs]
  have h : corr |t| = corr t := by
    rcases le_total 0 t with ht | ht
    · rw [abs_of_nonneg ht]
    rw [abs_of_nonpos ht, corr_neg]
  rw [h]
  ring

private theorem cos_local (k : ℝ) :
    Tendsto (fun t : ℝ ↦ (1 - cos (k * t)) / t ^ 2) (𝓝[≠] 0) (𝓝 (k ^ 2 / 2)) := by
  have hd : HasDerivAt (fun t ↦ sin (k * t / 2)) (k / 2) 0 := by
    simpa using (((hasDerivAt_id' (0:ℝ)).const_mul k).div_const 2).sin
  have h : Tendsto (fun t ↦ sin (k * t / 2) / t) (𝓝[≠] 0) (𝓝 (k / 2)) := by
    simpa [smul_eq_mul, div_eq_mul_inv, mul_comm] using hd.tendsto_slope_zero
  rw [show k ^ 2 / 2 = 2 * (k/2)^2 by ring]
  refine ((h.pow 2).const_mul 2).congr fun t ↦ ?_
  rw [div_pow, Real.sin_sq_eq_half_sub, mul_div_cancel₀ _ two_ne_zero]
  ring

theorem corr_cos_sandwich {p q : ℝ}
    (hp : p ^ 2 < 2 * deriv psi 1 / info - 5 / 4)
    (hq : 2 * deriv psi 1 / info - 5 / 4 < q ^ 2) :
    ∀ᶠ t in 𝓝 (0:ℝ), cos (q * t) ≤ corr t ∧ corr t ≤ cos (p * t) := by
  have hp' := (cos_local p).eventually_lt corr_local (by linarith)
  have hq' := corr_local.eventually_lt (cos_local q) (by linarith)
  filter_upwards [eventually_nhdsWithin_iff.mp (hp'.and hq')] with t h
  by_cases he' : t = 0
  · simp [he', corr_zero]
  obtain ⟨ht, ht'⟩ := h he'
  have he := sq_pos_of_ne_zero he'
  have hlo := (div_lt_div_iff_of_pos_right he).mp ht
  have hup := (div_lt_div_iff_of_pos_right he).mp ht'
  constructor <;> linarith

theorem corr_deficit_le (t : ℝ) : 2 * (1 - corr t) ≤ 18 * t ^ 2 := by
  rcases eq_or_ne t 0 with rfl | ht
  · norm_num [corr_zero]
  by_cases h : |t| ≤ 1
  · have hp := abs_pos.mpr ht
    have he : corr |t| = corr t := by
      rcases le_total 0 t with he | he
      · rw [abs_of_nonneg he]
      rw [abs_of_nonpos he, corr_neg]
    have hu := integral_mono_of_nonneg (ae_of_all _ fun v ↦ sq_nonneg (quotient |t| v))
      ((shifted_memLp (-log 2)).integrable_sq.const_mul 18)
      (ae_of_all _ (quotient_le hp h))
    simp only [quotient, div_pow, integral_div, corr_deficit, he, sq_abs, integral_const_mul,
      shifted_unit, mul_one] at hu
    exact (div_le_iff₀ (sq_pos_of_ne_zero ht)).mp hu
  have hh := pow_le_pow_left₀ (by norm_num) (le_of_not_ge h) 2
  rw [sq_abs] at hh
  linarith [corr_nonneg t]

private theorem corr_diff_sq (t u : ℝ) :
    (corr t - corr u)^2 ≤ 2 * (1 - corr (t - u)) := by
  let f (x : ℝ) := stationary (x+t) - stationary (x+u)
  let d := corr t - corr u
  have hf : MemLp f 2 volume := (shifted_memLp t).sub (shifted_memLp u)
  have h₁ : (∫ x, f x ^ 2) = 2 * (1 - corr (t - u)) := by
    rw [← corr_deficit, ← integral_add_right_eq_self
      (fun v ↦ (stationary (v + (t - u)) - stationary v)^2) u]
    simp [f, add_assoc]
  have hg : Integrable (fun x ↦ stationary x * f x) := stationary_memLp.integrable_mul hf
  have h₂ : (∫ x, stationary x * f x) = d := by
    unfold f
    simp only [mul_sub]
    exact integral_sub (f := fun x ↦ stationary x * stationary (x+t))
      (g := fun x ↦ stationary x * stationary (x+u))
      (stationary_memLp.integrable_mul (shifted_memLp t))
      (stationary_memLp.integrable_mul (shifted_memLp u))
  have hi := hf.integrable_sq
  have hj := hg.const_mul (2 * d)
  have hk := hi.sub hj
  simp only [Pi.sub_def] at hk
  have hp : 0 ≤ ∫ x, f x ^ 2 - 2 * d * (stationary x * f x) + d ^ 2 * stationary x ^ 2 :=
    integral_nonneg fun x ↦ by
      simp only [Pi.zero_apply]
      linarith only [sq_nonneg (f x - d * stationary x)]
  rw [integral_add hk (stationary_memLp.integrable_sq.const_mul _), integral_sub hi hj,
    integral_const_mul, integral_const_mul, h₁, h₂, stationary_sq_integral] at hp
  change d ^ 2 ≤ _
  linarith

theorem corr_lipschitz : LipschitzWith 5 corr := by
  apply LipschitzWith.of_dist_le_mul
  intro t u
  rw [Real.dist_eq, Real.dist_eq]
  norm_num
  apply le_of_sq_le_sq _ (by positivity)
  rw [mul_pow, sq_abs, sq_abs]
  linarith only [corr_diff_sq t u, corr_deficit_le (t - u), sq_nonneg (t-u)]

theorem corr_continuous : Continuous corr := corr_lipschitz.continuous

end
end Asymptotics.GenBetaRidge
end
