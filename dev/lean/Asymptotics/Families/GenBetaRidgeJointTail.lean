module

public import Asymptotics.Families.GenBetaRidgeGridLaw

set_option linter.style.header false

/-! # Gaussian bounds for two simultaneous ridge excursions

Both signed coordinates exceeding the threshold forces their sum to
exceed twice that level. A Chernoff bound for this one linear functional
works even when the joint Gaussian law is singular.

## Deviations

The correlation bound is allowed to exceed one. The bound is useful for
comparison with a single excursion when the correlation stays below one.
-/

public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {J : Type*} [Fintype J]

theorem grid_negative (a : J → ℝ) :
    HasLaw (fun x j ↦ -x j) (gridGaussian a) (gridGaussian a) := by
  let F : (J → ℝ) →L[ℝ] (J → ℝ) := -ContinuousLinearMap.id ℝ _
  refine ⟨F.measurable.aemeasurable, ?_⟩
  change (gridGaussian a).map F = gridGaussian a
  apply gaussian_pi_ext
  · intro i
    rw [integral_map F.measurable.aemeasurable (measurable_pi_apply i).aestronglyMeasurable]
    change (∫ x, -x i ∂gridGaussian a) = _
    rw [integral_neg, grid_mean, neg_zero]
  · intro i j
    rw [covariance_map_fun (measurable_pi_apply i).aestronglyMeasurable
      (measurable_pi_apply j).aestronglyMeasurable F.measurable.aemeasurable]
    change cov[fun x ↦ -x i, fun x ↦ -x j; gridGaussian a] = _
    rw [covariance_fun_neg_left, covariance_fun_neg_right, neg_neg]

private theorem linear_tail (a : J → ℝ) (L : StrongDual ℝ (J → ℝ))
    {u ρ : ℝ} (hu : 0 ≤ u) (hp : 0 ≤ ρ)
    (hm : (∫ x, L x ∂gridGaussian a) = 0)
    (hv : Var[L; gridGaussian a] ≤ 2 * (1 + ρ)) :
    (gridGaussian a).real {x | 2 * u ≤ L x} ≤ exp (-(u^2)/(1+ρ)) := by
  let t := u / (1 + ρ)
  have ht : 0 ≤ t := by unfold t; positivity
  have hl : HasLaw L (gaussianReal 0 (Var[L; gridGaussian a]).toNNReal) (gridGaussian a) :=
    ⟨L.measurable.aemeasurable, by rw [IsGaussian.map_eq_gaussianReal, hm]⟩
  have hi : Integrable (fun x ↦ exp (t * L x)) (gridGaussian a) := by
    rw [← mgf_pos_iff, mgf_gaussianReal hl]
    exact exp_pos _
  refine (measure_ge_le_exp_mul_mgf (2 * u) ht hi).trans ?_
  rw [mgf_gaussianReal hl, ← exp_add, exp_le_exp, zero_mul, zero_add,
    Real.coe_toNNReal _ (variance_nonneg _ _)]
  calc
    _ ≤ -t * (2 * u) + 2 * (1 + ρ) * t ^ 2 / 2 := by gcongr
    _ = _ := by
      have h : 0 < 1 + ρ := by positivity
      unfold t
      field_simp
      ring

theorem grid_joint_tail (a : J → ℝ) (i j : J) {u σ τ ρ : ℝ}
    (hu : 0 ≤ u) (hs : |σ| = 1) (ht : |τ| = 1) (hp : 0 ≤ ρ)
    (hc : σ * τ * targetCov (a i) (a j) ≤ ρ) :
    (gridGaussian a).real {x | u < σ * x i ∧ u < τ * x j} ≤ exp (-(u^2)/(1+ρ)) := by
  let L : StrongDual ℝ (J → ℝ) := σ • ContinuousLinearMap.proj i + τ • ContinuousLinearMap.proj j
  have hl (x : J → ℝ) : L x = σ * x i + τ * x j := rfl
  have h2 (k : J) : MemLp (fun x ↦ x k) 2 (gridGaussian a) :=
    (grid_memLp_three a k).mono_exponent (by norm_num)
  have hv (k : J) : Var[fun x ↦ x k; gridGaussian a] = 1 := by
    rw [← covariance_self (h2 k).aemeasurable, grid_cov, targetCov_self]
  refine le_trans (measureReal_mono ?_) (linear_tail a L hu hp ?_ ?_)
  · intro x hx
    change 2 * u ≤ L x
    rw [hl, two_mul]
    exact add_le_add hx.1.le hx.2.le
  · simp_rw [hl]
    rw [integral_add ((h2 i).const_mul σ |>.integrable (by norm_num))
      ((h2 j).const_mul τ |>.integrable (by norm_num)),
      integral_const_mul, integral_const_mul, grid_mean, grid_mean, mul_zero, mul_zero, add_zero]
  · change Var[fun x ↦ σ * x i + τ * x j; gridGaussian a] ≤ _
    rw [variance_fun_add ((h2 i).const_mul σ) ((h2 j).const_mul τ), variance_const_mul,
      variance_const_mul, hv, hv, covariance_const_mul_left, covariance_const_mul_right,
      grid_cov, ← sq_abs σ, ← sq_abs τ, hs, ht]
    linarith

end Asymptotics.GenBetaRidge
end
