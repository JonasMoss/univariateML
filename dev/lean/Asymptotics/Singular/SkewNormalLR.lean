module

public import Asymptotics.Singular.SkewNormalLimit
public import Asymptotics.Inference.Wilks
public import Asymptotics.Chaining.ShellWilks

set_option linter.style.header false

public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open Asymptotics.Chaining
open scoped ENNReal NNReal

namespace Asymptotics.Singular.SkewNormal

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "N0" => gaussianReal 0 1

@[expose] noncomputable def nullDomain : Set V := centeredDomain ∩ {p | p 2 = 0}

theorem null_truth_mem : truth ∈ nullDomain := ⟨truth_mem, by simp [truth]⟩

theorem null_consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity nullDomain m) :
    Consistent P m.estimate truth := by
  obtain ⟨M,hM,G,hG,hconf⟩ := competitive_confinement sample
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε he
  let A := rectangle M ∩ {p : V | ε ≤ dist (toCentered p) truth}
  have hA : IsCompact A := (rectangle_compact hM).inter_right
    (isClosed_le continuous_const (continuous_toCentered.dist continuous_const))
  have ht : truth ∉ A := by
    intro h
    have hh := h.2
    change ε ≤ dist (toCentered truth) truth at hh
    rw [toCentered_truth,dist_self] at hh
    linarith
  obtain ⟨H,hH,hsep⟩ := compact_wald_separation sample hA inter_subset_left ht
  let F (n : ℕ) : Set Ω := {w | ¬ (m.estimate n w ∈ nullDomain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) nullDomain (m.estimate n w))}
  have hF : Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) := hmax
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (hG.add hH).add hF)
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  have hsub : {w | ε ≤ dist (m.estimate n w) truth} ⊆ ((G n)ᶜ ∪ (H n)ᶜ) ∪ F n := by
    intro w hw
    by_contra hb
    have hg : w ∈ G n := not_not.mp fun h ↦ hb (Or.inl (Or.inl h))
    have hh : w ∈ H n := not_not.mp fun h ↦ hb (Or.inl (Or.inr h))
    have hfit : m.estimate n w ∈ nullDomain ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n w) nullDomain (m.estimate n w) :=
      not_not.mp fun h ↦ hb (Or.inr h)
    let p := toDirect (m.estimate n w)
    have hp : p ∈ directDomain := toDirect_mem hfit.1.1
    have hc : averageLog sample n w truth ≤ averageLog sample n w p := by
      have h := hfit.2 null_truth_mem
      change sampleLogLikelihood sample logDensity n w truth ≤
        sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
      have he : sampleLogLikelihood sample logDensity n w truth =
          sampleLogLikelihood sample directLogDensity n w truth := by
        unfold sampleLogLikelihood
        simp [logDensity,toDirect_truth]
      rw [he] at h
      exact mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)
    have hK := hconf n w hg p hp hc
    have hA' : p ∈ A := by
      refine ⟨hK,?_⟩
      change ε ≤ dist (toCentered p) truth
      rw [show toCentered p = m.estimate n w from toCentered_toDirect hfit.1.1]
      exact hw
    exact (not_lt_of_ge hc) (hsep n w hh p hA')
  exact (measure_mono hsub).trans ((measure_union_le _ _).trans
    (add_le_add (measure_union_le _ _) le_rfl))



/-- Quadratic trial point, with the third coordinate set to zero under the null. -/
@[expose] noncomputable def lrTrial (held : Bool) (z : V) : V :=
  WithLp.toLp 2 ![z 0, z 1 / 2, if held then 0 else 6*z 2]

theorem lrTrial_continuous (held : Bool) : Continuous (lrTrial held) := by
  unfold lrTrial
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp
  · exact PiLp.continuous_apply 2 _ _
  · exact (PiLp.continuous_apply 2 _ _).div_const _
  · cases held
    · exact continuous_const.mul (PiLp.continuous_apply 2 _ _)
    · exact continuous_const

theorem lrTrial_growth (held : Bool) (z a : V) (ha : held = true → a 2 = 0) :
    (⟪informationEquiv a,a⟫/2 - ⟪z,a⟫) -
      (⟪informationEquiv (lrTrial held z),lrTrial held z⟫/2 - ⟪z,lrTrial held z⟫) =
      ⟪informationEquiv (a-lrTrial held z),a-lrTrial held z⟫/2 := by
  simp only [← ContinuousLinearEquiv.coe_coe, informationEquiv_operator, information_inner]
  simp [PiLp.inner_apply, Fin.sum_univ_three, lrTrial, PiLp.sub_apply]
  cases held
  · simp
    ring
  · simp [ha rfl]
    ring

theorem score_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) :
    TendstoInDistribution (normalizedScore sample score) atTop
      (Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1) : V → V)
      (fun _ ↦ P) (multivariateGaussian 0 (information 1)⁻¹) := by
  let I := information 1
  have hmid (x : V) : Matrix.toEuclideanCLM (𝕜 := ℝ) I
      (Matrix.toEuclideanCLM (𝕜 := ℝ) I⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv I ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef one_pos).isUnit), map_one]
    rfl
  exact ((scoreMoments.inverse_information_clt sample).continuous_comp
    (Matrix.toEuclideanCLM (𝕜 := ℝ) I).continuous).congr
    (fun n ↦ ae_of_all P fun w ↦ hmid _) (ae_of_all _ fun _ ↦ rfl)

theorem optimized_error_standard {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m : EstimatorSequence Ω V)
    (held : Bool)
    (hmax : MaximizesInProbability sample logDensity (if held then nullDomain else centeredDomain) m) :
    TendstoInMeasure P (fun n w ↦
      sampleLogLikelihood sample logDensity n w truth - sampleLogLikelihood sample logDensity n w (m.estimate n w) -
      (⟪informationEquiv (lrTrial held (normalizedScore sample score n w)),lrTrial held (normalizedScore sample score n w)⟫/2 -
        ⟪normalizedScore sample score n w,lrTrial held (normalizedScore sample score n w)⟫))
      atTop (fun _ ↦ 0) := by
  have hc : Consistent P m.estimate truth := by
    cases held
    · exact consistent sample m hmax
    · exact null_consistent sample m hmax
  have hclt := (score_limit sample).continuous_comp (lrTrial_continuous held)
  apply shellLikelihood.optimized_error (by decide) (by decide) sample m _ hc hmax
    (fun n w ↦ lrTrial held (normalizedScore sample score n w))
    hclt
  · intro n w hn hp
    cases held
    · exact hp
    · exact ⟨hp, by simp [parameter,truth,lrTrial,PiLp.add_apply,PiLp.smul_apply]⟩
  · intro k hk n w hn hm
    dsimp only
    rw [lrTrial_growth held _ _ (by
      intro h
      subst held
      have hh : m.estimate n w 2 = 0 := hm.2
      simp [rootNError,parameter,truth,PiLp.smul_apply,PiLp.sub_apply,hh])]
    linarith [hk (rootNError m.estimate parameter.truth n w - lrTrial held (normalizedScore sample score n w))]

@[expose] noncomputable def symmetryLR {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (sample : IIDSample P ν) (m f : EstimatorSequence Ω V) (n : ℕ) (w : Ω) : ℝ :=
  2*(sampleLogLikelihood sample logDensity n w (m.estimate n w) -
    sampleLogLikelihood sample logDensity n w (f.estimate n w))

theorem lr_equivalence_standard {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity centeredDomain m)
    (hf : MaximizesInProbability sample logDensity nullDomain f) :
    TendstoInMeasure P (fun n w ↦ symmetryLR sample m f n w -
      6*(normalizedScore sample score n w 2)^2) atTop (fun _ ↦ 0) := by
  have h₁ := optimized_error_standard sample m false hm
  have h₂ := optimized_error_standard sample f true hf
  rw [tendstoInMeasure_iff_norm] at h₁ h₂ ⊢
  intro δ hδ
  let A (n : ℕ) (w : Ω) := sampleLogLikelihood sample logDensity n w truth
  let M (n : ℕ) (w : Ω) := sampleLogLikelihood sample logDensity n w (m.estimate n w)
  let F (n : ℕ) (w : Ω) := sampleLogLikelihood sample logDensity n w (f.estimate n w)
  let B (n : ℕ) (w : Ω) (held : Bool) :=
    ⟪informationEquiv (lrTrial held (normalizedScore sample score n w)), lrTrial held (normalizedScore sample score n w)⟫/2 -
      ⟪normalizedScore sample score n w,lrTrial held (normalizedScore sample score n w)⟫
  let S₁ (n : ℕ) := {w | δ/4 ≤ |A n w - M n w - B n w false|}
  let S₂ (n : ℕ) := {w | δ/4 ≤ |A n w - F n w - B n w true|}
  have ht₁ : Tendsto (fun n ↦ P (S₁ n)) atTop (𝓝 0) := by
    simpa only [S₁,A,M,B,sub_zero,Real.norm_eq_abs] using h₁ (δ/4) (by positivity)
  have ht₂ : Tendsto (fun n ↦ P (S₂ n)) atTop (𝓝 0) := by
    simpa only [S₂,A,F,B,sub_zero,Real.norm_eq_abs] using h₂ (δ/4) (by positivity)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using ht₁.add ht₂) (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := S₁ n ∪ S₂ n) ?_).trans (measure_union_le _ _)
  intro w hw
  by_contra hb
  simp only [mem_union,not_or] at hb
  have h1 := abs_lt.mp (lt_of_not_ge (show ¬ δ/4 ≤ |A n w-M n w-B n w false| from hb.1))
  have h2 := abs_lt.mp (lt_of_not_ge (show ¬ δ/4 ≤ |A n w-F n w-B n w true| from hb.2))
  have he : 2*(B n w true-B n w false) = 6*(normalizedScore sample score n w 2)^2 := by
    simp only [B, ← ContinuousLinearEquiv.coe_coe, informationEquiv_operator, information_inner]
    simp [lrTrial, PiLp.inner_apply, Fin.sum_univ_three]
    ring
  change δ ≤ ‖2*(M n w-F n w)-6*(normalizedScore sample score n w 2)^2 - 0‖ at hw
  rw [sub_zero,Real.norm_eq_abs,← he] at hw
  exact (not_lt_of_ge hw) (abs_lt.mpr ⟨by linarith [h1.2,h2.1],by linarith [h1.1,h2.2]⟩)


theorem lr_measurable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (sample : IIDSample P ν) (m f : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (symmetryLR sample m f n) P := by
  have h (a : EstimatorSequence Ω V) :
      AEMeasurable (fun w ↦ sampleLogLikelihood sample logDensity n w (a.estimate n w)) P := by
    apply Finset.aemeasurable_fun_sum
    intro i _
    let q := fun w ↦ toDirect (a.estimate n w)
    have hq : Measurable q := toDirect_measurable.comp (a.measurable_estimate n)
    have hqj (j : Fin 3) : Measurable (fun w ↦ q w j) :=
      (PiLp.continuous_apply 2 _ j).measurable.comp hq
    let z := fun w ↦ (sample.obs i w-q w 0)/q w 1
    have hz : AEMeasurable z P :=
      ((sample.law i).aemeasurable.sub (hqj 0).aemeasurable).div (hqj 1).aemeasurable
    change AEMeasurable (fun w ↦ log (2 / q w 1 * UnivariateML.SkewLSGaussian.φ (z w) *
      UnivariateML.SkewLSGaussian.Φ (q w 2*z w))) P
    exact (((aemeasurable_const.div (hqj 1).aemeasurable).mul
      (phi_continuous.measurable.comp_aemeasurable hz)).mul
      (UnivariateML.SkewLSGaussian.cdf_continuous.measurable.comp_aemeasurable
        ((hqj 2).aemeasurable.mul hz))).log
  exact ((h m).sub (h f)).const_mul 2

theorem score_square_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) :
    TendstoInDistribution (fun n w ↦ 6*(normalizedScore sample score n w 2)^2)
      atTop id (fun _ ↦ P) (chiSquareLaw 1) := by
  have hc : Continuous (fun z : V ↦ 6*(z 2)^2) :=
    continuous_const.mul ((PiLp.continuous_apply 2 _ 2).pow 2)
  have hl := (score_limit sample).continuous_comp hc
  let I := information 1
  have he (z : V) : Matrix.toEuclideanCLM (𝕜 := ℝ) I z 2 = z 2 / 6 := by
    simp [I, Matrix.ofLp_toEuclideanCLM, Matrix.mulVec_diagonal, information]
    ring
  have hN : HasLaw (fun z : V ↦ z 2) (gaussianReal 0 6) (multivariateGaussian 0 I⁻¹) := by
    have h := measurePreserving_eval_multivariateGaussian (μ := (0 : V))
      (Matrix.posDef_inv_iff.mpr (information_posDef one_pos)).posSemidef (i := (2 : Fin 3))
    rw [information_inverse 1 one_pos] at h
    refine ⟨by fun_prop, ?_⟩
    change Measure.map (fun z : V ↦ z 2) (multivariateGaussian 0 (information 1)⁻¹) = gaussianReal 0 6
    rw [information_inverse 1 one_pos]
    simpa using h.map_eq
  have hs := gaussianReal_div_const hN (sqrt 6)
  have hvar : (6 : ℝ≥0) / ⟨(sqrt 6)^2,sq_nonneg _⟩ = 1 := by
    apply NNReal.eq
    change (6:ℝ) / (sqrt 6)^2 = 1
    rw [Real.sq_sqrt (by norm_num : (0:ℝ) ≤ 6)]
    norm_num
  have hs' : HasLaw (fun z : V ↦ z 2 / sqrt 6) (gaussianReal 0 1) (multivariateGaussian 0 I⁻¹) := by
    have hv : (6 : ℝ≥0) / NNReal.mk ((sqrt 6)^2) (sq_nonneg _) = 1 := hvar
    simpa only [zero_div,hv] using hs
  clear hs
  have hmap := (HasLaw.comp (Y := fun x : ℝ ↦ x^2)
    ⟨(show Measurable (fun x : ℝ ↦ x^2) by fun_prop).aemeasurable, rfl⟩ hs').map_eq
  have hmap' : (multivariateGaussian (0 : V) I⁻¹).map
      (fun z ↦ 6*(Matrix.toEuclideanCLM (𝕜 := ℝ) I z 2)^2) = chiSquareLaw 1 := by
    rw [chiSquareLaw_one, ← hmap]
    congr 1
    funext z
    change 6*(Matrix.toEuclideanCLM (𝕜 := ℝ) I z 2)^2 = (z 2 / sqrt 6)^2
    rw [he,div_pow,div_pow,Real.sq_sqrt (by norm_num : (0:ℝ) ≤ 6)]
    ring
  change (multivariateGaussian (0 : V) (information 1)⁻¹).map (fun z ↦ 6*(Matrix.toEuclideanCLM (𝕜 := ℝ) (information 1) z 2)^2) = chiSquareLaw 1 at hmap'
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  simpa only [Function.comp_def,Measure.map_id,hmap'] using hl.tendsto

theorem lr_limit_standard {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (sample : IIDSample P N0) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity centeredDomain m)
    (hf : MaximizesInProbability sample logDensity nullDomain f) :
    TendstoInDistribution (symmetryLR sample m f) atTop id (fun _ ↦ P) (chiSquareLaw 1) :=
  limit_of_sub_tendstoInMeasure (score_square_limit sample) (lr_measurable sample m f)
    (lr_equivalence_standard sample m f hm hf)


theorem affineParam_null_mem (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    affineParam ξ ω p ∈ nullDomain ↔ p ∈ nullDomain := by
  change (affineParam ξ ω p ∈ centeredDomain ∧ p 2 = 0) ↔ _
  rw [affineParam_mem ξ hω]
  rfl

theorem normalizeParam_null_mem (ξ : ℝ) {ω : ℝ} (hω : 0 < ω) (p : V) :
    normalizeParam ξ ω p ∈ nullDomain ↔ p ∈ nullDomain := by
  rw [← affineParam_null_mem ξ hω,affineParam_normalizeParam ξ hω]

@[expose] noncomputable def lrNormalizeEstimate {Ω : Type*} [MeasurableSpace Ω]
    (ξ ω : ℝ) (m : EstimatorSequence Ω V) : EstimatorSequence Ω V where
  estimate n w := normalizeParam ξ ω (m.estimate n w)
  measurable_estimate n := (normalizeParam_continuous ξ ω).measurable.comp (m.measurable_estimate n)

theorem lrNormalizeEstimate_maximizes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ξ ω : ℝ} (hω : 0 < ω) (sample : IIDSample P (normalTruthLaw ξ ω))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity centeredDomain m) :
    MaximizesInProbability (normalizeSample hω sample) logDensity centeredDomain
      (lrNormalizeEstimate ξ ω m) := by
  unfold MaximizesInProbability at *
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw hfit
  apply hw
  have hp : normalizeParam ξ ω (m.estimate n w) ∈ centeredDomain :=
    (normalizeParam_mem ξ hω _).mpr hfit.1
  refine ⟨hp,?_⟩
  intro q hq
  have h := hfit.2 ((affineParam_mem ξ hω q).mpr hq)
  change sampleLogLikelihood sample logDensity n w (affineParam ξ ω q) ≤
    sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
  rw [← affineParam_normalizeParam ξ hω (m.estimate n w),
    normalized_sampleLog hω sample n w hq,normalized_sampleLog hω sample n w hp] at h
  change sampleLogLikelihood (normalizeSample hω sample) logDensity n w q ≤
    sampleLogLikelihood (normalizeSample hω sample) logDensity n w (normalizeParam ξ ω (m.estimate n w))
  linarith only [h]

theorem lrNormalizeEstimate_null_maximizes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ξ ω : ℝ} (hω : 0 < ω) (sample : IIDSample P (normalTruthLaw ξ ω))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity nullDomain m) :
    MaximizesInProbability (normalizeSample hω sample) logDensity nullDomain
      (lrNormalizeEstimate ξ ω m) := by
  unfold MaximizesInProbability at *
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hw hfit
  apply hw
  have hp : normalizeParam ξ ω (m.estimate n w) ∈ nullDomain :=
    (normalizeParam_null_mem ξ hω _).mpr hfit.1
  refine ⟨by simpa [lrNormalizeEstimate] using hp,?_⟩
  intro q hq
  have h := hfit.2 ((affineParam_null_mem ξ hω q).mpr hq)
  change sampleLogLikelihood sample logDensity n w (affineParam ξ ω q) ≤
    sampleLogLikelihood sample logDensity n w (m.estimate n w) at h
  rw [← affineParam_normalizeParam ξ hω (m.estimate n w),
    normalized_sampleLog hω sample n w hq.1,normalized_sampleLog hω sample n w hp.1] at h
  simp only [mem_ofPred_eq,lrNormalizeEstimate]
  change sampleLogLikelihood (normalizeSample hω sample) logDensity n w q ≤
    sampleLogLikelihood (normalizeSample hω sample) logDensity n w (normalizeParam ξ ω (m.estimate n w))
  linarith only [h]


/-- The normalized Hermite score, computed from standardized observations. -/
@[expose] noncomputable def hermiteScore {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (sample : IIDSample P ν) (n : ℕ) (w : Ω) : ℝ :=
  (sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, H3 (sample.obs i w)/6

theorem normalizedScore_hermite {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (sample : IIDSample P ν) (n : ℕ) (w : Ω) :
    normalizedScore sample score n w 2 = hermiteScore sample n w := by
  simp [normalizedScore,hermiteScore,PiLp.smul_apply,score,symmetryScore]

/-- Positive affine transport of the LR and its Hermite-score equivalence.
The transported likelihoods agree on the successful-fit event. -/
theorem lr_equivalence_affine {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity centeredDomain m)
    (hf : MaximizesInProbability sample logDensity nullDomain f) :
    TendstoInMeasure P (fun n w ↦ symmetryLR sample m f n w -
      6*(hermiteScore (normalizeSample hω sample) n w)^2) atTop (fun _ ↦ 0) := by
  let s := normalizeSample hω sample
  let m' := lrNormalizeEstimate ξ ω m
  let f' := lrNormalizeEstimate ξ ω f
  have h := lr_equivalence_standard s m' f'
    (lrNormalizeEstimate_maximizes hω sample m hm)
    (lrNormalizeEstimate_null_maximizes hω sample f hf)
  simp only [normalizedScore_hermite] at h
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro δ hδ
  let A (n : ℕ) := {w | δ ≤ ‖symmetryLR s m' f' n w - 6*(hermiteScore s n w)^2 - 0‖}
  let B (n : ℕ) := {w | ¬ (m.estimate n w ∈ centeredDomain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) centeredDomain (m.estimate n w))}
  let C (n : ℕ) := {w | ¬ (f.estimate n w ∈ nullDomain ∧
    IsMaxOn (sampleLogLikelihood sample logDensity n w) nullDomain (f.estimate n w))}
  have ha : Tendsto (fun n ↦ P (A n)) atTop (𝓝 0) := h δ hδ
  have hb : Tendsto (fun n ↦ P (B n)) atTop (𝓝 0) := hm
  have hc : Tendsto (fun n ↦ P (C n)) atTop (𝓝 0) := hf
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using (ha.add hb).add hc) (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  refine (measure_mono (t := (A n ∪ B n) ∪ C n) ?_).trans
    ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) le_rfl))
  intro w hw
  by_contra hh
  have hma : m.estimate n w ∈ centeredDomain :=
    (not_not.mp (fun h ↦ hh (Or.inl (Or.inr h))) : _ ∧ _).1
  have hfa : f.estimate n w ∈ nullDomain :=
    (not_not.mp (fun h ↦ hh (Or.inr h)) : _ ∧ _).1
  have hmp := (normalizeParam_mem ξ hω _).mpr hma
  have hfp := (normalizeParam_mem ξ hω _).mpr hfa.1
  have e₁ := normalized_sampleLog hω sample n w hmp
  have e₂ := normalized_sampleLog hω sample n w hfp
  rw [affineParam_normalizeParam ξ hω] at e₁ e₂
  have he : symmetryLR sample m f n w = symmetryLR s m' f' n w := by
    unfold symmetryLR
    dsimp [m',f',s,lrNormalizeEstimate]
    have e₁' : sampleLogLikelihood sample logDensity n w (m.estimate n w) =
      sampleLogLikelihood s logDensity n w (m'.estimate n w) - (n:ℝ)*log ω  := by simpa [s,m',lrNormalizeEstimate] using e₁
    have e₂' : sampleLogLikelihood sample logDensity n w (f.estimate n w) =
      sampleLogLikelihood s logDensity n w (f'.estimate n w) - (n:ℝ)*log ω  := by simpa [s,f',lrNormalizeEstimate] using e₂
    linarith
  apply hh
  left; left
  change δ ≤ ‖symmetryLR s m' f' n w - 6*(hermiteScore s n w)^2 - 0‖
  change δ ≤ ‖symmetryLR sample m f n w - 6*(hermiteScore s n w)^2 - 0‖ at hw
  simpa only [← he] using hw

/-- Wilks at every normal truth, with both nuisance coordinates free. -/
theorem lr_limit_affine {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity centeredDomain m)
    (hf : MaximizesInProbability sample logDensity nullDomain f) :
    TendstoInDistribution (symmetryLR sample m f) atTop id (fun _ ↦ P) (chiSquareLaw 1) := by
  apply limit_of_sub_tendstoInMeasure _ (lr_measurable sample m f)
    (lr_equivalence_affine hω sample m f hm hf)
  simpa only [normalizedScore_hermite] using score_square_limit (normalizeSample hω sample)

/-- Explicit square-of-standard-normal version of the symmetry LR law. -/
theorem lr_limit_normal_square {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ξ ω : ℝ} (hω : 0 < ω)
    (sample : IIDSample P (normalTruthLaw ξ ω)) (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity centeredDomain m)
    (hf : MaximizesInProbability sample logDensity nullDomain f) :
    TendstoInDistribution (symmetryLR sample m f) atTop id (fun _ ↦ P)
      (Measure.map (fun x : ℝ ↦ x^2) N0) := by
  have h := lr_limit_affine hω sample m f hm hf
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  simpa only [Measure.map_id,chiSquareLaw_one] using h.tendsto

end Asymptotics.Singular.SkewNormal
end
