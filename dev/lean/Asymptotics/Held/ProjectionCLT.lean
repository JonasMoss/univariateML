module

public import Asymptotics.Held.Limit
public import Asymptotics.Held.CoordinateGeneral

import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Held

variable {d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem op_inv_left {n : ℕ} {J : Matrix (Fin n) (Fin n) ℝ} (hJ : J.PosDef)
    (x : EuclideanSpace ℝ (Fin n)) : op J⁻¹ (op J x) = x := by
  rw [← mul_apply_eq_comp, ← map_mul,
    Matrix.nonsing_inv_mul J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
  rfl

theorem op_inv_right {n : ℕ} {J : Matrix (Fin n) (Fin n) ℝ} (hJ : J.PosDef)
    (x : EuclideanSpace ℝ (Fin n)) : op J (op J⁻¹ x) = x := by
  rw [← mul_apply_eq_comp, ← map_mul,
    Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit), map_one]
  rfl

/-- Recover the free score from the full inverse-information score, then
multiply by inverse *free* information. -/
@[expose] noncomputable def scoreLimitMap (A : F →L[ℝ] E) (J : Matrix (Fin d) (Fin d) ℝ) :
    E →L[ℝ] F :=
  (op (information A J)⁻¹).comp (A.adjoint.comp (op J))

theorem scoreLimitMap_adjoint (A : F →L[ℝ] E) (ha : Function.Injective A)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) (x : F) :
    (scoreLimitMap A J).adjoint x = op J (A (op (information A J)⁻¹ x)) := by
  have hK := Matrix.posDef_inv_iff.mpr (information_posDef ha hJ)
  have h1 : (op J).adjoint = op J := by
    rw [← ContinuousLinearMap.star_eq_adjoint, ← map_star, show star J = J from hJ.isHermitian.eq]
  have h2 : (op (information A J)⁻¹).adjoint = op (information A J)⁻¹ := by
    rw [← ContinuousLinearMap.star_eq_adjoint, ← map_star, show star (information A J)⁻¹ = (information A J)⁻¹ from hK.isHermitian.eq]
  simp [scoreLimitMap, ContinuousLinearMap.adjoint_comp, h1, h2]

/-- Pushforward of the all-free Gaussian by the correct score projection. -/
theorem map_scoreLimitGaussian (A : F →L[ℝ] E) (ha : Function.Injective A)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) :
    (multivariateGaussian (0 : E) J⁻¹).map (scoreLimitMap A J) =
      multivariateGaussian (0 : F) (information A J)⁻¹ := by
  let K := information A J
  have hK := information_posDef ha hJ
  apply IsGaussian.ext
  · change (∫ x, x ∂(multivariateGaussian (0 : E) J⁻¹).map (scoreLimitMap A J)) = _
    rw [ContinuousLinearMap.integral_id_map IsGaussian.integrable_id (scoreLimitMap A J),
      integral_id_multivariateGaussian, integral_id_multivariateGaussian', map_zero]
  ext x y
  rw [covarianceBilin_map IsGaussian.memLp_two_id,
    covarianceBilin_multivariateGaussian (Matrix.posDef_inv_iff.mpr hJ).posSemidef,
    covarianceBilin_multivariateGaussian (Matrix.posDef_inv_iff.mpr hK).posSemidef,
    ← inner_toEuclideanCLM, ← inner_toEuclideanCLM]
  simp only [scoreLimitMap_adjoint A ha hJ, op_inv_left hJ]
  change ⟪op J (A (op K⁻¹ x)), A (op K⁻¹ y)⟫ = ⟪x, op K⁻¹ y⟫
  rw [information_inner_comm hJ.isHermitian]
  change ⟪A (op K⁻¹ x), op J (A (op K⁻¹ y))⟫ =
    ⟪x, op K⁻¹ y⟫
  rw [← ContinuousLinearMap.adjoint_inner_right A]
  change ⟪op K⁻¹ x, A.adjoint (op J (A (op K⁻¹ y)))⟫ = _
  rw [← show op K (op K⁻¹ y) = A.adjoint (op J (A (op K⁻¹ y))) from by
    rw [show K = information A J from rfl, information_operator]; rfl, op_inv_right hK,
    information_inner_comm (Matrix.posDef_inv_iff.mpr hK).isHermitian]

/-- Direct continuous-mapping projection of the all-free score CLT. -/
theorem project_score_limit {sample : IIDSample P ν} {score : X → E}
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (h : TendstoInDistribution
      (fun n ω ↦ op J⁻¹ (normalizedScore sample score n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 J⁻¹))
    (A : F →L[ℝ] E) (ha : Function.Injective A) :
    TendstoInDistribution
      (fun n ω ↦ op (information A J)⁻¹
        (normalizedScore sample (fun x ↦ A.adjoint (score x)) n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information A J)⁻¹) := by
  have hc := h.continuous_comp (scoreLimitMap A J).continuous
  have he (n : ℕ) (ω : Ω) :
      scoreLimitMap A J (op J⁻¹ (normalizedScore sample score n ω)) =
        op (information A J)⁻¹
          (normalizedScore sample (fun x ↦ A.adjoint (score x)) n ω) := by
    simp [scoreLimitMap, op_inv_right hJ, normalizedScore, map_sum, map_smul]
  have hh := hc.congr (fun n ↦ ae_of_all P (he n)) (ae_of_all _ fun _ ↦ rfl)
  refine ⟨hh.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  convert hh.tendsto using 2
  simp [map_scoreLimitGaussian A ha hJ]

/-- Use the all-free Wald-local witness, including its Gaussian score
limit, but replace its global consistency field by slice consistency.
No score-moment assumptions beyond the all-free Gaussian score limit
are needed for this version. -/
theorem mle_limit_of_waldLocal {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) {I : E ≃L[ℝ] E} (hI : (I : E →L[ℝ] E) = op J)
    (H : WaldLocalLikelihood (Q := multivariateGaussian 0 J⁻¹)
      sample p L score I id)
    (A : F →L[ℝ] E) (ha : Isometry A) (t : F) (m : EstimatorSequence Ω F)
    (hc : Consistent P m.estimate t)
    (hm : MaximizesInProbability sample (fun x z ↦ L x (chart A p.truth t z))
      (point A p t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (information A J) := by
  have hK := information_posDef ha.injective hJ
  let T : F ≃L[ℝ] F := ContinuousLinearEquiv.equivOfInverse
    (op (information A J)) (op (information A J)⁻¹)
    (op_inv_left hK) (op_inv_right hK)
  have hInv (x : E) : I.symm x = op J⁻¹ x := by
    apply I.injective
    rw [ContinuousLinearEquiv.apply_symm_apply]
    change x = (I : E →L[ℝ] E) (op J⁻¹ x)
    rw [hI, op_inv_right hJ]
  have hCLT := H.score_limit
  simp_rw [hInv, ← H.score_eq] at hCLT
  have hCLT' := project_score_limit hJ hCLT A ha.injective
  have hmean : (∫ x, H.hessian x p.truth ∂ν) = -op J := by rw [H.mean_hessian, hI]
  have hlocal := local_restrict H.localLikelihood A ha t
  have hmean' : (∫ x, compress A (H.hessian x (chart A p.truth t t)) ∂ν) =
      -(T : F →L[ℝ] F) := by
    simpa [chart, T] using mean_hessian_restrict H.localLikelihood A hmean
  have h := hlocal.mle_limit sample m T hmean' hc hm.tendsto_failure_isMaxOn (by
    simpa [point, chart, T] using hCLT')
  exact ⟨hc, hK, h.2⟩

/-- Wald-local data plus confinement and separation of all-free
competitive parameters imply consistency and efficiency on the slice. -/
theorem mle_limit_waldLocal_confined {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) {I : E ≃L[ℝ] E} (hI : (I : E →L[ℝ] E) = op J)
    (H : WaldLocalLikelihood (Q := multivariateGaussian 0 J⁻¹)
      sample p L score I id)
    {K : Set E}
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L p.truth) (p.domain \ K) δ)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L p.truth)
      (K ∩ {z | ε ≤ dist z p.truth}) δ)
    (A : F →L[ℝ] E) (ha : Isometry A) (t : F) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x z ↦ L x (chart A p.truth t z))
      (point A p t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (information A J) := by
  apply mle_limit_of_waldLocal hJ hI H A ha t m ?_ hm
  apply consistent_of_excludes sample (chart_isometry A ha p.truth t)
    (by simpa [chart] using p.truth_mem) (K := K) ?_ ?_ m hm
  · simpa [chart] using hconf
  · simpa [chart] using hsep

/-- Wald-local data with a Wald compactification. -/
theorem mle_limit_waldLocal_wald {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) {I : E ≃L[ℝ] E} (hI : (I : E →L[ℝ] E) = op J)
    (H : WaldLocalLikelihood (Q := multivariateGaussian 0 J⁻¹)
      sample p L score I id)
    {K : Type*} [TopologicalSpace K] [CompactSpace K] {embed : E → K}
    (he : IsEmbedding embed) (hw : WaldCondition ν embed p.truth L)
    (A : F →L[ℝ] E) (ha : Isometry A) (t : F) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun x z ↦ L x (chart A p.truth t z))
      (point A p t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (information A J) := by
  apply mle_limit_of_waldLocal hJ hI H A ha t m ?_ hm
  have hw' : WaldCondition ν (embed ∘ chart A p.truth t) t
      (fun x z ↦ L x (chart A p.truth t z)) := wald_restrict _ (by simpa [chart] using hw)
  exact hw'.consistent_of_isMaxOn (he.comp (chart_isometry A ha p.truth t).isEmbedding)
    sample m (point A p t).truth_mem hm.tendsto_failure_isMaxOn

/-- Coordinate-slice restriction of the all-free Wald-local theorem, with
confinement and compact separation. The output information is exactly
the principal free-coordinate submatrix. -/
theorem coordinate_mle_limit_waldLocal_confined {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) {I : E ≃L[ℝ] E} (hI : (I : E →L[ℝ] E) = op J)
    (H : WaldLocalLikelihood (Q := multivariateGaussian 0 J⁻¹)
      sample p L score I id)
    {K : Set E}
    (hconf : ∃ δ > 0, Excludes P (meanGap sample L p.truth) (p.domain \ K) δ)
    (hsep : ∀ ε > (0 : ℝ), ∃ δ > 0, Excludes P (meanGap sample L p.truth)
      (K ∩ {z | ε ≤ dist z p.truth}) δ)
    (e : Fin k ↪ Fin d) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (chart (includeCoordinates e) p.truth (freeTruth e p.truth) z))
      (point (includeCoordinates e) p (freeTruth e p.truth)).domain m) :
    Consistent P m.estimate (freeTruth e p.truth) ∧
      Efficient P m.estimate (freeTruth e p.truth) (J.submatrix e e) := by
  have h := mle_limit_waldLocal_confined hJ hI H hconf hsep (includeCoordinates e)
    (includeCoordinates_isometry e) (freeTruth e p.truth) m hm
  rwa [includeCoordinates_information] at h

/-- Coordinate-slice restriction with a compact Wald chart instead of
explicit confinement. -/
theorem coordinate_mle_limit_waldLocal_wald {sample : IIDSample P ν} {p : InteriorPoint E}
    {L : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (hJ : J.PosDef) {I : E ≃L[ℝ] E} (hI : (I : E →L[ℝ] E) = op J)
    (H : WaldLocalLikelihood (Q := multivariateGaussian 0 J⁻¹)
      sample p L score I id)
    {K : Type*} [TopologicalSpace K] [CompactSpace K] {embed : E → K}
    (he : IsEmbedding embed) (hw : WaldCondition ν embed p.truth L)
    (e : Fin k ↪ Fin d) (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample
      (fun x z ↦ L x (chart (includeCoordinates e) p.truth (freeTruth e p.truth) z))
      (point (includeCoordinates e) p (freeTruth e p.truth)).domain m) :
    Consistent P m.estimate (freeTruth e p.truth) ∧
      Efficient P m.estimate (freeTruth e p.truth) (J.submatrix e e) := by
  have h := mle_limit_waldLocal_wald hJ hI H he hw (includeCoordinates e)
    (includeCoordinates_isometry e) (freeTruth e p.truth) m hm
  rwa [includeCoordinates_information] at h

end Asymptotics.Held

end
