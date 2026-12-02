module

public import Asymptotics.Chaining.Local
public import Asymptotics.Basic.Gaussian
public import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix

namespace Asymptotics.Chaining.NormalLocation

local notation "V" => EuclideanSpace ℝ (Fin 1)

/-- Standard normal location with known unit variance, centered at truth
zero. The log-density is written up to the additive normalizing constant. -/
@[expose] noncomputable def logDensity (x θ : V) : ℝ := -‖x-θ‖^2/2

@[expose] def parameter : InteriorPoint V := ⟨Set.univ, isOpen_univ, 0, mem_univ _⟩

/-- The normalized pointwise remainder is deterministic, equal to
minus half the displacement norm. Its L4 Lipschitz constant is 1/2. -/
noncomputable def localLikelihood :
    C1LocalLikelihood (stdGaussian V) parameter logDensity id (ContinuousLinearEquiv.refl ℝ V) where
  radius := 1
  radius_pos := by norm_num
  ball_subset := Set.subset_univ _
  remainder θ _ := -‖(θ : V)‖/2
  expansion θ x := by
    simp only [parameter, logDensity, sub_zero, id_eq]
    rw [norm_sub_sq_real]
    ring
  zero_remainder x := by simp [parameter]
  continuous_remainder x := continuous_subtype_val.norm.neg.div_const 2
  measurable_remainder θ := measurable_const
  lp_remainder θ := memLp_const _
  lipschitz := 1/2
  lip_remainder s t := by
    rw [integral_const]
    simp [Measure.real]
    have h : |(-‖(s : V)‖/2)-(-‖(t : V)‖/2)| ≤ (1/2)*dist s t := by
      rw [show -‖(s : V)‖/2 - -‖(t : V)‖/2 = (‖(t : V)‖-‖(s : V)‖)/2 by ring,
        abs_div, abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2)]
      have h := abs_norm_sub_norm_le (t : V) (s : V)
      rw [← dist_eq_norm, dist_comm] at h
      change |‖(t : V)‖-‖(s : V)‖| ≤ dist s t at h
      linarith
    have hh := pow_le_pow_left₀ (abs_nonneg _) h 4
    rw [← abs_pow, abs_of_nonneg (by positivity), mul_pow] at hh
    simpa [div_pow] using hh
  mean_expansion ε hε := by
    refine ⟨1, one_pos, fun θ _ ↦ ?_⟩
    rw [integral_const]
    simp [parameter]
    have h : 0 ≤ ε * ‖(θ : V)‖^2 := by positivity
    simpa only [show ‖(θ : V)‖ * (-‖(θ : V)‖ / 2) + ‖(θ : V)‖ ^ 2 / 2 = 0 by ring,
      abs_zero] using h
  symmetric x y := real_inner_comm _ _
  positive x hx := by simpa [real_inner_self_eq_norm_sq] using sq_pos_of_pos (norm_pos_iff.mpr hx)

/-- Information and score covariance for the held-variance normal model. -/
theorem scoreMoments : ScoreMoments (stdGaussian V) (id : V → V) (1 : Matrix (Fin 1) (Fin 1) ℝ) := by
  refine ⟨Matrix.PosDef.one, measurable_id, ?_, ?_, ?_⟩
  · intro t
    simpa only [Function.comp_def, id_eq, innerSL_apply_apply, real_inner_comm] using
      (innerSL ℝ t).comp_memLp' (IsGaussian.memLp_two_id (μ := stdGaussian V))
  · intro t
    simpa only [id_eq, innerSL_apply_apply, real_inner_comm] using
      integral_strongDual_stdGaussian (innerSL ℝ t)
  · intro t
    have he' : (fun x : V ↦ ⟪id x,t⟫) = (fun x : V ↦ ⟪t,x⟫) := funext fun _ ↦ real_inner_comm _ _
    rw [he', ← covarianceBilin_self (IsGaussian.memLp_two_id (μ := stdGaussian V)), covarianceBilin_stdGaussian]
    simp only [map_one, one_apply_eq_self]
    rfl


/-- Independent finite-sample check: every maximizer of the normal
location likelihood is the sample mean on the root-n scale. -/
theorem rootN_of_maximizer {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (sample : IIDSample P (stdGaussian V)) {n : ℕ} (hn : 0 < n) (w : Ω) (θ : V)
    (hmax : IsMaxOn (sampleLogLikelihood sample logDensity n w) Set.univ θ) :
    Real.sqrt (n : ℝ) • θ = normalizedScore sample id n w := by
  let s := Real.sqrt (n : ℝ)
  let u := normalizedScore sample id n w
  let b := s⁻¹ • u
  have hs : 0 < s := Real.sqrt_pos.mpr (by exact_mod_cast hn)
  have hs2 : s^2 = n := Real.sq_sqrt (by positivity)
  have hA (z : V) :
      sampleLogLikelihood sample logDensity n w 0 - sampleLogLikelihood sample logDensity n w z =
        (n : ℝ)*‖z‖^2/2 - ⟪∑ i ∈ Finset.range n, sample.obs i w,z⟫ := by
    simp only [sampleLogLikelihood, ← Finset.sum_sub_distrib]
    calc
      _ = ∑ i ∈ Finset.range n, (‖z‖^2/2 - ⟪sample.obs i w,z⟫) := by
        apply Finset.sum_congr rfl
        intro i _
        simp only [logDensity, sub_zero, norm_sub_sq_real]
        ring
      _ = _ := by
        simp [Finset.sum_sub_distrib, sum_inner, nsmul_eq_mul]
        ring
  have hQ (z : V) :
      sampleLogLikelihood sample logDensity n w 0 - sampleLogLikelihood sample logDensity n w z =
        ‖s • z‖^2/2 - ⟪u,s • z⟫ := by
    rw [hA, norm_smul, Real.norm_of_nonneg hs.le, mul_pow, hs2]
    dsimp [u, normalizedScore]
    change _ = _ - ⟪s⁻¹ • (∑ i ∈ Finset.range n, sample.obs i w),s • z⟫
    rw [real_inner_smul_left, real_inner_smul_right]
    field_simp
  have hb : s • b = u := by dsimp [b]; rw [smul_smul, mul_inv_cancel₀ hs.ne', one_smul]
  have hcmp := hmax (show b ∈ (Set.univ : Set V) from mem_univ _)
  change sampleLogLikelihood sample logDensity n w b ≤ sampleLogLikelihood sample logDensity n w θ at hcmp
  have hQa := hQ θ
  have hQb := hQ b
  rw [hb, real_inner_self_eq_norm_sq] at hQb
  have hgap := norm_sub_sq_real (s • θ) u
  rw [← real_inner_comm (s • θ) u] at hgap
  have hzero : ‖s • θ - u‖^2 ≤ 0 := by linarith
  exact sub_eq_zero.mp (norm_eq_zero.mp (by nlinarith [norm_nonneg (s • θ-u)]))

/-- Consistency follows from the exact normal maximizer and the known
score CLT, independently of the new C1 theorem. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (stdGaussian V)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    Consistent P m.estimate 0 := by
  have hc := scoreMoments.inverse_information_clt sample
  simp only [inv_one, map_one, one_apply_eq_self, multivariateGaussian_zero_one] at hc
  have hl : TendstoInMeasure P (fun n w ↦ rootNError m.estimate 0 n w -
      normalizedScore sample id n w) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      hmax.tendsto_failure_isMaxOn (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    apply measure_mono
    intro w hw hg
    have he := rootN_of_maximizer sample hn w (m.estimate n w) hg
    simp [rootNError, he, not_le_of_gt hε] at hw
  exact consistent_of_rootN_limit (m := m) (limit_of_sub_tendstoInMeasure hc
    (fun n ↦ (((m.measurable_estimate n).sub_const _).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hl)

/-- Check the new C1 route on a normal location fit: the known unit-variance
root-n Gaussian limit is recovered from the explicit remainder and score
moments. Consistency is supplied by the independent normal maximizer check. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (sample : IIDSample P (stdGaussian V)) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    TendstoInMeasure P (fun n w ↦ rootNError m.estimate 0 n w -
      normalizedScore sample id n w) atTop (fun _ ↦ 0) ∧
    Consistent P m.estimate 0 ∧ Efficient P m.estimate 0 (1 : Matrix (Fin 1) (Fin 1) ℝ) := by
  have hI : (ContinuousLinearEquiv.refl ℝ V : V →L[ℝ] V) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) (1 : Matrix (Fin 1) (Fin 1) ℝ) := by
    rw [map_one]
    rfl
  have h := localLikelihood.efficient_mle_limit (by decide) (by decide) sample m 1 scoreMoments hI
    (consistent sample m hmax) hmax
  simpa [parameter, inv_one, map_one, one_apply_eq_self] using h

end Asymptotics.Chaining.NormalLocation
end
