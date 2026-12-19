module

public import Asymptotics.Families.GenBetaRidgeGaussian
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-! # Gaussian projections for the ridge scan

A finite projection depends only on the target covariance entries. A
common rescaling of all powers preserves those entries, and the bulk is
independent of any subvector indexed by nonzero powers.

## Deviations

These are exact properties of the finite comparison laws. Independence
of the empirical process is not assumed or concluded.
-/

public section
open Real MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge

variable {J K : Type*} [Fintype J] [Fintype K]

private theorem dual_expansion [DecidableEq J] (L : StrongDual ℝ (J → ℝ)) :
    L = ∑ i : J, L (Pi.single i 1) • (ContinuousLinearMap.proj i : StrongDual ℝ (J → ℝ)) := by
  ext x
  simp only [sum_apply, smul_apply,
    ContinuousLinearMap.proj_apply, smul_eq_mul]
  calc
    L x = L (∑ i : J, Pi.single i (x i)) := by simp [LinearMap.sum_single_apply]
    _ = _ := by
      rw [map_sum]
      refine Finset.sum_congr rfl fun i _ ↦ ?_
      rw [show Pi.single i (x i) = x i • (Pi.single i 1 : J → ℝ) by
        rw [← Pi.single_smul, smul_eq_mul, mul_one],
        map_smul, smul_eq_mul, mul_comm]

omit [Fintype J] in
theorem gaussian_pi_ext [Finite J] {μ ν : Measure (J → ℝ)} [IsGaussian μ] [IsGaussian ν]
    (hm : ∀ i, (∫ x, x i ∂μ) = ∫ x, x i ∂ν)
    (hc : ∀ i j, cov[fun x ↦ x i, fun x ↦ x j; μ] =
      cov[fun x ↦ x i, fun x ↦ x j; ν]) : μ = ν := by
  classical
  let := Fintype.ofFinite J
  apply IsGaussian.ext_covarianceBilinDual
  · ext i
    let f : StrongDual ℝ (J → ℝ) := .proj i
    change f (∫ x, x ∂μ) = f (∫ x, x ∂ν)
    rw [← f.integral_comp_id_comm IsGaussian.integrable_id,
      ← f.integral_comp_id_comm IsGaussian.integrable_id]
    exact hm i
  have he (i j : J) : covarianceBilinDual μ (.proj i) (.proj j) =
      covarianceBilinDual ν (.proj i) (.proj j) := by
    rw [covarianceBilinDual_eq_covariance IsGaussian.memLp_two_id,
      covarianceBilinDual_eq_covariance IsGaussian.memLp_two_id]
    exact hc i j
  ext L R
  rw [dual_expansion L, dual_expansion R]
  simp only [map_sum, map_smul, sum_apply,
    smul_apply, he]

theorem grid_cov (a : J → ℝ) (i j : J) :
    cov[fun x ↦ x i, fun x ↦ x j; gridGaussian a] = targetCov (a i) (a j) := by
  simp only [covariance, grid_mean, sub_zero, grid_second]

theorem grid_project {a : J → ℝ} {b : K → ℝ} (f : K → J)
    (hc : ∀ i j, targetCov (a (f i)) (a (f j)) = targetCov (b i) (b j)) :
    HasLaw (fun x i ↦ x (f i)) (gridGaussian b) (gridGaussian a) := by
  let F : (J → ℝ) →L[ℝ] (K → ℝ) := .pi fun i ↦ .proj (f i)
  refine ⟨F.measurable.aemeasurable, ?_⟩
  change (gridGaussian a).map F = gridGaussian b
  apply gaussian_pi_ext
  · intro i
    rw [integral_map F.measurable.aemeasurable (measurable_pi_apply i).aestronglyMeasurable]
    exact (grid_mean a (f i)).trans (grid_mean b i).symm
  · intro i j
    rw [covariance_map_fun (measurable_pi_apply i).aestronglyMeasurable
      (measurable_pi_apply j).aestronglyMeasurable F.measurable.aemeasurable]
    exact (grid_cov a (f i) (f j)).trans ((hc i j).trans (grid_cov b i j).symm)

theorem grid_translate {a : J → ℝ} {t : K → ℝ} (f : K → J) (c : ℝ)
    (ha : ∀ i, a (f i) = exp (t i + c)) :
    HasLaw (fun x i ↦ x (f i)) (gridGaussian (fun i ↦ exp (t i))) (gridGaussian a) := by
  refine grid_project f fun i j ↦ ?_
  simp [targetCov, ha, exp_ne_zero]

omit [Fintype K] in
theorem grid_independent [Finite K] {a : J → ℝ} (i : J) (hi : a i = 0)
    (f : K → J) (hf : ∀ k, a (f k) ≠ 0) :
    IndepFun (fun x ↦ x i) (fun x k ↦ x (f k)) (gridGaussian a) := by
  let := Fintype.ofFinite K
  let F : (J → ℝ) →L[ℝ] (Unit → ℝ) := .pi fun _ ↦ .proj i
  let G : (J → ℝ) →L[ℝ] (K → ℝ) := .pi fun k ↦ .proj (f k)
  have h : IndepFun (fun x (_ : Unit) ↦ x i) (fun x k ↦ x (f k)) (gridGaussian a) := by
    apply HasGaussianLaw.indepFun_of_covariance_eval
    · exact (IsGaussian.hasGaussianLaw_id (μ := gridGaussian a)).map (F.prod G)
    · intro _ k
      simpa [targetCov, hi, hf k] using grid_cov a i (f k)
  exact h.comp (measurable_pi_apply ()) measurable_id

end Asymptotics.GenBetaRidge
end
