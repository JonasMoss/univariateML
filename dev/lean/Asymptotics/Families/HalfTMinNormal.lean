module

public import Asymptotics.Families.HalfTMin
import Asymptotics.Face.Halfspace
public import Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Families.HalfTNormalInformation
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-! # Joint limit at standard half-normal truth

The log-scale and inverse-df scores are computed at the sample minimum.
The resulting bivariate Gaussian has the non-diagonal information matrix.
The endpoint contributes an independent exponential.

## Deviations

This result concerns the score experiment at zero location and unit scale.
It does not assume consistency or identify the extended maximizing estimator.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.HalfTMin
open Threshold HalfTNormalInformation

local notation "E" => EuclideanSpace ℝ (Fin 2)

noncomputable def standardScore (x : ℝ) : E :=
  WithLp.toLp 2 ![scaleScore x, shapeScore x]

noncomputable def standardInfo : Matrix (Fin 2) (Fin 2) ℝ :=
  !![2, 2; 2, 7 / 2]

theorem standard_info_pos : standardInfo.PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · change standardInfoᴴ = standardInfo
    ext i j
    fin_cases i <;> fin_cases j <;> simp [Matrix.conjTranspose_apply, standardInfo]
  intro z hz
  simp only [star_trivial, Matrix.vec2_dotProduct, Fin.isValue, Matrix.mulVec]
  change 0 < z 0 * (2 * z 0 + 2 * z 1) + z 1 * (2 * z 0 + 7 / 2 * z 1)
  by_cases h1 : z 1 = 0
  · have h0 : z 0 ≠ 0 := by
      intro h
      apply hz
      funext i
      fin_cases i <;> simp [h, h1]
    rw [h1]
    nlinarith [sq_pos_of_ne_zero h0]
  · nlinarith [sq_nonneg (z 0 + z 1), sq_pos_of_ne_zero h1]

theorem standard_moments (hQ : IsProbabilityMeasure Q) :
    ScoreMoments Q standardScore standardInfo := by
  let : IsProbabilityMeasure Q := hQ
  obtain ⟨hs, ha, hss, hsa, haa⟩ := score_products
  have is : MemLp scaleScore 2 Q :=
    (memLp_two_iff_integrable_sq (by unfold scaleScore; fun_prop)).mpr
      (Integrable.of_integral_ne_zero (by rw [hss]; norm_num))
  have ia : MemLp shapeScore 2 Q :=
    (memLp_two_iff_integrable_sq (by unfold shapeScore; fun_prop)).mpr
      (Integrable.of_integral_ne_zero (by rw [haa]; norm_num))
  have he (v : E) (x : ℝ) :
      ⟪standardScore x, v⟫ = scaleScore x * v 0 + shapeScore x * v 1 := by
    simp [standardScore, PiLp.inner_apply, Fin.sum_univ_two, mul_comm]
  have hi (v : E) : MemLp (fun x ↦ ⟪standardScore x, v⟫) 2 Q := by
    simp_rw [he]
    exact (is.mul_const _).add (ia.mul_const _)
  refine ⟨standard_info_pos, ?_, hi, ?_, ?_⟩
  · apply (PiLp.continuous_toLp 2 _).measurable.comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · change Measurable scaleScore
      unfold scaleScore
      fun_prop
    · change Measurable shapeScore
      unfold shapeScore
      fun_prop
  · intro v
    simp_rw [he]
    rw [integral_add ((is.mul_const _).integrable (by norm_num))
      ((ia.mul_const _).integrable (by norm_num)), integral_mul_const, integral_mul_const,
      hs, ha]
    ring
  · have hcov : scoreCovariance Q standardScore = standardInfo := by
      have hrev : (∫ x, shapeScore x * scaleScore x ∂Q) = 2 := by
        simpa only [mul_comm] using hsa
      ext i j
      fin_cases i <;> fin_cases j <;>
        simp [scoreCovariance, standardScore, standardInfo, covariance, hs, ha,
          ← pow_two, hss, hsa, haa, hrev]
    intro v
    rw [scoreCovariance_variance hi, hcov]

/-- The standard half-normal experiment with both nuisance coordinates free. -/
theorem standard_joint {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P Q) :
    let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * sampleMin s n ω,
      normalizedScore s (fun x ↦ standardScore (x - sampleMin s n ω)) n ω))
      atTop id (fun _ ↦ P)
      ((expMeasure (sqrt (2 / Real.pi))).prod (multivariateGaussian 0 standardInfo)) := by
  let : IsProbabilityMeasure Q := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let a : E := WithLp.toLp 2 ![1, -1 / 2]
  let b : E := WithLp.toLp 2 ![0, 1 / 4]
  let k : E := WithLp.toLp 2 ![-1, -1 / 4]
  have he (t x : ℝ) : normalScore a b k t x = standardScore (x - t) := by
    ext i
    fin_cases i <;> simp [normalScore, a, b, k, standardScore, scaleScore, shapeScore] <;> ring
  have hm : ScoreMoments Q (normalScore a b k 0) standardInfo := by
    rw [show normalScore a b k 0 = standardScore by funext x; rw [he, sub_zero]]
    exact standard_moments inferInstance
  have h := normal_joint (μ := 0) (σ := 1) one_pos s a b k hm
  have hg (t : ℝ) : normalScore a b k t = fun x ↦ standardScore (x - t) := funext (he t)
  simp only [show hnormDensity 0 1 0 = sqrt (2 / Real.pi) by simp [hnormDensity],
    sub_zero, hg] at h
  exact h

/-- The unstandardized numerator of the shape decision after fitting scale by RMS,
divided by four times the square root of the sample size. -/
noncomputable def quartic (n : ℕ) (y : ℕ → ℝ) :=
  ((∑ i ∈ Finset.range n, (y i)^4) -
    3 * (∑ i ∈ Finset.range n, (y i)^2)^2 / n) / (4 * sqrt n)

theorem quartic_identity (n : ℕ) (y : ℕ → ℝ) :
    let z := (sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, standardScore (y i)
    quartic n y = z 1 - z 0 - 3 / 4 * (sqrt n)⁻¹ * (z 0)^2 := by
  by_cases hn : n = 0
  · simp [hn, quartic]
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hsq := sqrt_pos.mpr hn'
  simp only [quartic, PiLp.smul_apply, WithLp.ofLp_sum, Finset.sum_apply, standardScore,
    Matrix.cons_val_one, Matrix.cons_val_zero, smul_eq_mul, shapeScore, scaleScore,
    Finset.sum_sub_distrib, ← Finset.sum_div, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_range, nsmul_eq_mul, mul_one]
  field_simp
  ring_nf
  rw [sq_sqrt hn'.le]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Limit of the actual quartic contrast with both the minimum and the
restricted scale fitted. Its variance is the efficient information. -/
theorem quartic_limit (s : IIDSample P Q) :
    TendstoInDistribution (fun n ω ↦ quartic n (fun i ↦ s.obs i ω - sampleMin s n ω))
      atTop id (fun _ ↦ P) (gaussianReal 0 (3 / 2 : ℝ).toNNReal) := by
  let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
  let M := (expMeasure (sqrt (2 / Real.pi))).prod (multivariateGaussian 0 standardInfo)
  let F := fun p : (ℝ × E) × ℝ ↦ p.1.2 1 - p.1.2 0 - 3 / 4 * p.2 * (p.1.2 0)^2
  have hc : TendstoInMeasure P (fun (n : ℕ) _ ↦ (sqrt n)⁻¹) atTop (fun _ ↦ (0 : ℝ)) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
      (ae_of_all _ fun _ ↦
        (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop)
  have hh := (standard_joint s).continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous F by unfold F; fun_prop) hc (fun n ↦ aemeasurable_const)
  have ht : TendstoInDistribution
      (fun n ω ↦ quartic n (fun i ↦ s.obs i ω - sampleMin s n ω))
      atTop (fun p : ℝ × E ↦ p.2 1 - p.2 0) (fun _ ↦ P) M := by
    refine hh.congr (fun n ↦ ae_of_all P fun ω ↦ (quartic_identity n _).symm)
      (ae_of_all _ fun p ↦ ?_)
    simp [F]
  let v : E := WithLp.toLp 2 ![-1, 1]
  have hs : HasLaw Prod.snd (multivariateGaussian 0 standardInfo) M :=
    ⟨measurable_snd.aemeasurable, by
      unfold M
      rw [Measure.map_snd_prod, measure_univ, one_smul]⟩
  have hg := (Face.gaussian_information_coordinate standard_info_pos.posSemidef v).comp hs
  have hv : ⟪v, Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2) standardInfo v⟫ = 3 / 2 := by
    rw [Matrix.inner_toEuclideanCLM]
    norm_num [v, standardInfo, dotProduct, Matrix.mulVec, Fin.sum_univ_two]
  have he : (fun p : ℝ × E ↦ ⟪v, p.2⟫) = fun p ↦ p.2 1 - p.2 0 := by
    funext p
    simp [v, PiLp.inner_apply, Fin.sum_univ_two]
    ring
  have hmap := hg.map_eq
  rw [hv] at hmap
  change M.map (fun p ↦ ⟪v, p.2⟫) = _ at hmap
  rw [he] at hmap
  refine ⟨ht.forall_aemeasurable, aemeasurable_id, ?_⟩
  convert ht.tendsto using 2
  congr 1
  apply Subtype.ext
  exact (Measure.map_id).trans hmap.symm

theorem quartic_sign (s : IIDSample P Q) :
    Tendsto (fun n ↦ P {ω | quartic n (fun i ↦ s.obs i ω - sampleMin s n ω) ≤ 0})
      atTop (𝓝 (1 / 2)) :=
  Face.gaussian_sign_probability (by positivity) (quartic_limit s)

/-- Equivalent form using residuals divided by the restricted RMS. -/
theorem quartic_rms_iff (n : ℕ) (y : ℕ → ℝ) :
    quartic n y ≤ 0 ↔
      (∑ i ∈ Finset.range n, (y i / sqrt ((∑ j ∈ Finset.range n, (y j)^2) / n))^4)
        ≤ 3 * n := by
  by_cases hn : n = 0
  · simp [hn, quartic]
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  let a := ∑ i ∈ Finset.range n, (y i)^2
  have ha : 0 ≤ a := Finset.sum_nonneg fun i _ ↦ sq_nonneg _
  rcases ha.eq_or_lt with h|h
  · have hz : ∀ i ∈ Finset.range n, y i = 0 := by
      intro i hi
      have hle : (y i)^2 ≤ a := Finset.single_le_sum (fun i _ ↦ sq_nonneg (y i)) hi
      nlinarith
    have h4 : (∑ i ∈ Finset.range n, (y i)^4) = 0 :=
      Finset.sum_eq_zero fun i hi ↦ by rw [hz i hi]; norm_num
    unfold a at h
    simp [quartic, h4, ← h]
  · change quartic n y ≤ 0 ↔ (∑ i ∈ Finset.range n, (y i / sqrt (a / n))^4) ≤ _
    have h4 : (sqrt (a / n))^4 = (a / n)^2 := by
      rw [show 4 = 2 * 2 by rfl, pow_mul, sq_sqrt (by positivity)]
    simp only [div_pow, ← Finset.sum_div, h4]
    unfold quartic
    change ((_ - 3 * a^2 / n) / (4 * sqrt n) ≤ 0) ↔ _
    rw [div_le_iff₀ (by positivity), zero_mul, sub_nonpos,
      div_le_iff₀ (by positivity)]
    field_simp

/-- The exact sample sign statistic has limiting nonpositive probability one half.
The identification of this sign with the global likelihood decision is separate. -/
theorem rms_sign (s : IIDSample P Q) :
    Tendsto (fun n ↦ P {ω |
      let y := fun i ↦ s.obs i ω - sampleMin s n ω
      (∑ i ∈ Finset.range n, (y i / sqrt ((∑ j ∈ Finset.range n, (y j)^2) / n))^4)
        ≤ 3 * n}) atTop (𝓝 (1 / 2)) := by
  simpa only [quartic_rms_iff] using quartic_sign s

#print axioms standard_joint
#print axioms rms_sign

end Asymptotics.HalfTMin
