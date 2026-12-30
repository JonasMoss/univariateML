module

public import Asymptotics.Families.PowbendTilt
public import Asymptotics.Basic.ScoreCovariance
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-!
# Mean map and information at a fitted power-bend face

The first derivative of the log partition is the statistic mean.
The derivative of that mean is the covariance, positive definite
because the first three ranks separate directions.

## Deviations

The exponent exceeds three. All derivatives are within the model.
-/

@[expose] public section

open Set Filter Topology RealInnerProductSpace MeasureTheory ProbabilityTheory
open UnivariateML.Powbend

namespace Asymptotics.Powbend.Joint

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

open Real

def μ (p : V) := law (coord p)

def T (i : Fin 2) (k : ℕ) : ℝ := statistic k i

def partition (p : V) := log (Z (coord p))

def m (p : V) : V := WithLp.toLp 2 fun i ↦ raw (T i) p * exp (-partition p)

def S (p : V) (k : ℕ) : V := statistic k - m p

def J (p : V) := scoreCovariance (μ p) statistic

variable {p : V}

theorem isProb (hp : regular p) : IsProbabilityMeasure (μ p) := prob (valid hp)

theorem mass (hp : regular p) (k : ℕ) : (μ p).real {k} = W p k / Z (coord p) := by
  rw [measureReal_def, μ, singleton_mass, ENNReal.toReal_ofReal (exp_pos _).le,
    logMass, exp_sub, exp_log (Z_pos (valid hp))]
  rfl

theorem rank_mem (hp : regular p) : MemLp rank 2 (μ p) := by
  let _ := isProb hp
  apply (memLp_two_iff_integrable_sq Measurable.of_discrete.aestronglyMeasurable).mpr
  rw [← Measure.sum_smul_dirac (μ p)]
  apply integrable_sum_dirac (fun i ↦ measure_ne_top _ _)
  refine Summable.of_norm_bounded ((summable_weight (Boundary.valid
    (show 1 < p 0 - 1 - 1 by linarith [hp.1]) le_rfl)).div_const (Z (coord p))) ?_
  intro k
  change ‖(μ p).real {k} * ‖rank k ^ 2‖‖ ≤ _
  rw [mass hp, Real.norm_of_nonneg (sq_nonneg _),
    Real.norm_of_nonneg (mul_nonneg (div_nonneg (show 0 ≤ W p k from (weight_pos _ _).le)
      (Z_pos (valid hp)).le) (sq_nonneg _)), div_mul_eq_mul_div,
    Boundary.lower_power, Boundary.lower_power, mul_assoc, pow_two]
  exact div_le_div_of_nonneg_right
    (mul_le_mul_of_nonneg_right (w_bound (q := p) le_rfl hp.2 k)
      (mul_self_nonneg _)) (Z_pos (valid hp)).le

theorem component_mem (hp : regular p) (i : Fin 2) : MemLp (T i) 2 (μ p) :=
  (rank_mem hp).mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ component_bound k i)

theorem projection_mem (hp : regular p) (v : V) :
    MemLp (fun k ↦ ⟪statistic k, v⟫) 2 (μ p) := by
  apply ((rank_mem hp).mul_const (2 * ‖v‖)).mono' Measurable.of_discrete.aestronglyMeasurable
  apply ae_of_all
  intro k
  rw [Real.norm_eq_abs]
  exact (inner_bound v k).trans_eq (by ring)

theorem raw_eq (hp : regular p) {a : ℕ → ℝ} (hi : Integrable a (μ p)) :
    raw a p = Z (coord p) * ∫ k, a k ∂μ p := by
  rw [integral_countable hi, ← tsum_mul_left]
  apply tsum_congr
  intro k
  rw [smul_eq_mul, mass hp, ← mul_assoc, mul_div_cancel₀ _ (Z_pos (valid hp)).ne']

theorem mean_component (hp : regular p) (i : Fin 2) :
    m p i = ∫ k, T i k ∂μ p := by
  let _ := isProb hp
  change raw (T i) p * exp (-log (Z (coord p))) = _
  rw [exp_neg, exp_log (Z_pos (valid hp)), raw_eq hp ((component_mem hp i).integrable
    (by norm_num))]
  field_simp [(Z_pos (valid hp)).ne']

theorem project (k : ℕ) (v : V) : ⟪statistic k, v⟫ = ∑ i, T i k * v i := by
  simp [T, PiLp.inner_apply, RCLike.inner_apply, mul_comm]

theorem projection_mean (hp : regular p) (v : V) :
    (∫ k, ⟪statistic k, v⟫ ∂μ p) = ⟪m p, v⟫ := by
  let _ := isProb hp
  simp_rw [project]
  rw [integral_finsetSum _ (fun i _ ↦
    ((component_mem hp i).integrable (by norm_num)).mul_const (v i))]
  simp only [PiLp.inner_apply, Real.inner_apply, mean_component hp,
    integral_mul_const]

theorem row (hp : regular p) (i : Fin 2) (v : V) :
    cov[T i, fun k ↦ ⟪statistic k, v⟫; μ p] = op (J p) v i := by
  let _ := isProb hp
  simp_rw [project]
  rw [covariance_fun_sum_right (fun j ↦ (component_mem hp j).mul_const (v j))
    (component_mem hp i)]
  simp_rw [covariance_mul_const_right]
  exact (congrFun (Matrix.ofLp_toEuclideanCLM (J p) v) i).symm

theorem score_moments (hp : regular p) : ScoreMoments (μ p) (S p) (J p) := by
  let _ := isProb hp
  have he : J p = scoreCovariance (μ p) (S p) := by
    ext i j
    change cov[T i, T j; μ p] = cov[fun k ↦ T i k - m p i, fun k ↦ T j k - m p j; μ p]
    rw [covariance_sub_const_left ((component_mem hp i).integrable (by norm_num)),
      covariance_sub_const_right ((component_mem hp j).integrable (by norm_num))]
  rw [he]
  apply ScoreMoments.of_projections Measurable.of_discrete
  · intro v
    simp only [S, inner_sub_left]
    exact (projection_mem hp v).sub (memLp_const _)
  · intro v
    simp only [S, inner_sub_left]
    rw [integral_sub ((projection_mem hp v).integrable (by norm_num)) (integrable_const _),
      projection_mean hp]
    simp [Measure.real]
  · intro v hv
    apply coord_injective
    apply identifies (a := ⟪m p, v⟫)
    intro k
    have hk : ⟪S p k, v⟫ = 0 := by
      by_contra hne
      rw [ae_iff] at hv
      have hm : law (coord p) {k} = 0 := measure_mono_null (singleton_subset_iff.mpr hne) hv
      rw [singleton_mass, ENNReal.ofReal_eq_zero] at hm
      exact hm.not_gt (exp_pos _)
    rw [S, inner_sub_left, statistic_inner] at hk
    rw [show potential (coord 0) k = 0 by simp [potential, coord], sub_zero]
    exact sub_eq_zero.mp hk

theorem partition_derivative (hp : regular p) :
    HasFDerivWithinAt partition (innerSL ℝ (m p)) D p := by
  let _ := isProb hp
  have hz : HasFDerivWithinAt (fun q ↦ Z (coord q))
      (Z (coord p) • innerSL ℝ (m p)) D p := by
    have he : (fun q ↦ Z (coord q)) = raw (fun _ ↦ 1) := by
      ext q
      simp [raw, W, Z]
    rw [he]
    apply raw_derivative hp (fun k ↦ by simpa using rank_one k)
    intro v
    have h := raw_eq hp ((projection_mem hp v).integrable (by norm_num))
    rw [projection_mean hp] at h
    simpa only [raw, mul_one, smul_apply, smul_eq_mul,
      innerSL_apply_apply] using h.symm
  have h := hz.log (Z_pos (valid hp)).ne'
  rw [inv_smul_smul₀ (Z_pos (valid hp)).ne'] at h
  exact h

theorem logMass_derivative (hp : regular p) (k : ℕ) :
    HasFDerivWithinAt (fun q ↦ logMass k (coord q)) (innerSL ℝ (S p k)) D p := by
  have h := ((innerSL ℝ (statistic k)).hasFDerivAt (x := p)).hasFDerivWithinAt.fun_sub
    (partition_derivative hp)
  simpa only [innerSL_apply_apply, statistic_inner, partition, S, map_sub, logMass] using h

theorem mean_derivative (hp : regular p) : HasFDerivWithinAt m (op (J p)) D p := by
  let _ := isProb hp
  apply (hasFDerivWithinAt_piLp 2).mpr
  intro i
  let rowMap := (EuclideanSpace.proj i).comp (op (J p))
  have hd : HasFDerivWithinAt (raw (T i))
      (Z (coord p) • (rowMap + m p i • innerSL ℝ (m p))) D p := by
    apply raw_derivative hp (fun k ↦ component_bound k i)
    intro v
    have h := raw_eq hp ((component_mem hp i).integrable_mul (projection_mem hp v))
    have hcov := row hp i v
    rw [covariance_eq_sub (component_mem hp i) (projection_mem hp v),
      projection_mean hp, ← mean_component hp, sub_eq_iff_eq_add] at hcov
    rw [hcov] at h
    change Z (coord p) * (op (J p) v i + m p i * ⟪m p, v⟫) = _
    rw [← h]
    simp only [raw, T, Pi.mul_apply, mul_assoc]
  have h := hd.fun_mul (partition_derivative hp).neg.exp
  change HasFDerivWithinAt (fun q ↦ raw (T i) q * exp (-partition q)) rowMap D p
  convert h using 1
  ext v : 1
  simp only [smul_apply, add_apply, neg_apply, Pi.neg_apply, smul_eq_mul]
  rw [show m p i = raw (T i) p * exp (-partition p) by rfl, partition, exp_neg,
    exp_log (Z_pos (valid hp))]
  field_simp [(Z_pos (valid hp)).ne']
  ring

end
end Asymptotics.Powbend.Joint

end
