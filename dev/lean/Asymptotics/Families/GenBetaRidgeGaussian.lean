module

public import Asymptotics.Families.GenBetaRidgeRow
public import Mathlib.Probability.Distributions.Gaussian.Multivariate
import Mathlib.MeasureTheory.Function.L2Space

set_option linter.style.header false

/-! # The finite Gaussian comparison law

Represent each nonzero index by its translated kernel in L². The bulk
uses a separate one-dimensional summand. Their Gram matrix defines a
Gaussian law on any finite grid, including grids with repeated indices.

## Deviations

This constructs finite laws only. No path continuity or extreme-value
limit is asserted.
-/

@[expose] public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {J : Type*} [Fintype J]

private theorem translate (t : ℝ) :
    MemLp (fun v ↦ stationary (v + t)) 2 volume :=
  stationary_memLp.comp_measurePreserving (measurePreserving_add_right volume t)

private def indexVec (a : ℝ) : Lp ℝ 2 (volume : Measure ℝ) :=
  if a = 0 then 0 else (translate (log a)).toLp _

private theorem index_inner {a b : ℝ} (ha : a ≠ 0) (hb : b ≠ 0) :
    inner ℝ (indexVec a) (indexVec b) = corr (log b - log a) := by
  rw [indexVec, indexVec, ite_eq_right ha, ite_eq_right hb, L2.inner_def, ← stationary_cov]
  refine integral_congr_ae ?_
  filter_upwards [(translate (log a)).coeFn_toLp, (translate (log b)).coeFn_toLp]
    with v hv hw
  simp [hv, hw, mul_comm]

omit [Fintype J] in
theorem grid_psd (a : J → ℝ) :
    (Matrix.of (fun i j ↦ targetCov (a i) (a j))).PosSemidef := by
  let h : J → ℝ := fun i ↦ if a i = 0 then 1 else 0
  have he : Matrix.of (fun i j ↦ targetCov (a i) (a j)) =
      Matrix.gram ℝ h + Matrix.gram ℝ (fun i ↦ indexVec (a i)) := by
    ext i j
    simp only [Matrix.of_apply, Matrix.add_apply, Matrix.gram_apply, targetCov, h]
    by_cases hi : a i = 0
    · simp [hi, indexVec]
    by_cases hj : a j = 0
    · simp [hi, hj, indexVec]
    simp [hi, hj, index_inner hi hj]
  rw [he]
  exact (Matrix.posSemidef_gram _ _).add (Matrix.posSemidef_gram _ _)

theorem targetCov_self (a : ℝ) : targetCov a a = 1 := by
  by_cases h : a = 0 <;> simp [targetCov, corr_zero, h]

open scoped Classical in
def gridGaussian (a : J → ℝ) : Measure (J → ℝ) :=
  (multivariateGaussian 0 (Matrix.of (fun i j ↦ targetCov (a i) (a j)))).map
    (PiLp.continuousLinearEquiv 2 ℝ (fun _ : J ↦ ℝ))

instance (a : J → ℝ) : IsGaussian (gridGaussian a) := by
  classical
  unfold gridGaussian
  infer_instance

theorem grid_marginal (a : J → ℝ) (i : J) :
    HasLaw (fun x ↦ x i) (gaussianReal 0 1) (gridGaussian a) := by
  classical
  refine ⟨(measurable_pi_apply i).aemeasurable, ?_⟩
  rw [gridGaussian, Measure.map_map (measurable_pi_apply i) (by fun_prop)]
  simpa [targetCov_self, Function.comp_def] using!
    (measurePreserving_eval_multivariateGaussian (μ := 0) (i := i) (grid_psd a)).map_eq

theorem grid_mean (a : J → ℝ) (i : J) :
    (∫ x, x i ∂gridGaussian a) = 0 :=
  (grid_marginal a i).integral_eq.trans integral_id_gaussianReal

theorem grid_second (a : J → ℝ) (i j : J) :
    (∫ x, x i * x j ∂gridGaussian a) = targetCov (a i) (a j) := by
  classical
  have h : cov[fun x ↦ x i, fun x ↦ x j; gridGaussian a] = targetCov (a i) (a j) := by
    rw [gridGaussian, covariance_map_fun]
    · exact covariance_eval_multivariateGaussian (μ := 0) (grid_psd a) i j
    · exact (measurable_pi_apply i).aestronglyMeasurable
    · exact (measurable_pi_apply j).aestronglyMeasurable
    · fun_prop
  simpa only [covariance, grid_mean, sub_zero] using h

theorem grid_memLp_three (a : J → ℝ) (i : J) :
    MemLp (fun x ↦ x i) 3 (gridGaussian a) :=
  (grid_marginal a i).memLp (memLp_id_gaussianReal' _ (by norm_num))

theorem grid_third (a : J → ℝ) (i : J) :
    (∫ x, |x i| ^ 3 ∂gridGaussian a) = ∫ z, |z| ^ 3 ∂gaussianReal 0 1 :=
  (grid_marginal a i).integral_comp (f := fun z ↦ |z| ^ 3) (by fun_prop)

end
end Asymptotics.GenBetaRidge
end
