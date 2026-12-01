module

public import Asymptotics.Convex.Likelihood
public import Asymptotics.Convex.Quadratic
public import Mathlib.Analysis.CStarAlgebra.Matrix

import Mathlib.Probability.Distributions.Gaussian.Fernique

set_option linter.style.header false

/-! # The Gaussian limit of a regular concave maximum likelihood estimator -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "operator" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

private theorem operator_inner_comm {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.IsHermitian)
    (x y : E) : ⟪operator J x, y⟫ = ⟪x, operator J y⟫ := by
  rw [← ContinuousLinearMap.adjoint_inner_left, ← ContinuousLinearMap.star_eq_adjoint,
    ← map_star]
  rw [show star J = J from hJ.eq]

/-- The moment and expansion hypotheses for an efficient concave MLE.
The variance of each projection is the information quadratic form.
`pointwise` is the stochastic remainder condition at the local scale. -/
structure RegularConcaveLikelihood (sample : IIDSample P ν) (parameter : InteriorPoint E)
    (logDensity : X → E → ℝ) (score : X → E) (J : Matrix (Fin d) (Fin d) ℝ) : Prop where
  concave : ∀ x, ConcaveOn ℝ parameter.domain (logDensity x)
  posDef : J.PosDef
  measurable_score : Measurable score
  square_integrable : ∀ t : E, MemLp (fun x ↦ ⟪score x, t⟫) 2 ν
  centered : ∀ t : E, (∫ x, ⟪score x, t⟫ ∂ν) = 0
  variance : ∀ t : E, Var[fun x ↦ ⟪score x, t⟫; ν] = ⟪operator J t, t⟫
  pointwise : ∀ h : E, TendstoInMeasure P
    (fun n ω ↦
      (∑ i ∈ Finset.range n, (logDensity (sample.obs i ω) parameter.truth -
        logDensity (sample.obs i ω) (parameter.truth + (Real.sqrt (n : ℝ))⁻¹ • h))) +
      ⟪normalizedScore sample score n ω, h⟫)
    atTop (fun _ ↦ ⟪operator J h, h⟫ / 2)

/-- A maximizing estimator has the inverse-information linear expansion and
the centered Gaussian limit with inverse-information covariance. -/
theorem RegularConcaveLikelihood.mle_limit
    {sample : IIDSample P ν} {parameter : InteriorPoint E}
    {logDensity : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : RegularConcaveLikelihood sample parameter logDensity score J)
    (m : EstimatorSequence Ω E)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ parameter.domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) parameter.domain (m.estimate n ω))})
      atTop (𝓝 0)) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        operator J⁻¹ (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧ Efficient P m.estimate parameter.truth J := by
  have hpos (t : E) (ht : t ≠ 0) : 0 < ⟪operator J t, t⟫ := by
    rw [real_inner_comm, inner_toEuclideanCLM]
    simpa using H.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp t ≠ 0 from fun h ↦ ht (WithLp.ofLp_injective 2 h))
  have hnonneg (t : E) : 0 ≤ ⟪operator J t, t⟫ := by
    by_cases ht : t = 0
    · simp [ht]
    exact (hpos t ht).le
  have hsym (x y : E) : ⟪operator J x, y⟫ = ⟪operator J y, x⟫ :=
    (operator_inner_comm H.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hinv := Matrix.posDef_inv_iff.mpr H.posDef
  have hmid (x : E) : operator J (operator J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit), map_one]
    rfl
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound (operator J) hpos
  let H' : ConcaveLikelihoodLocal sample parameter :=
    { logDensity := logDensity
      concave := H.concave
      score := score
      inverseHessian := operator J⁻¹
      quadratic := fun h ↦ ⟪operator J h, h⟫ / 2
      convex_quadratic := convex_quadratic (operator J) hsym hnonneg
      curvature := k / 2
      curvature_pos := by positivity
      growth := fun u h ↦ quadratic_growth (operator J) hsym hbound (hmid u) h
      pointwise := H.pointwise }
  let Q := multivariateGaussian (0 : E) J⁻¹
  let v : X → E := fun x ↦ operator J⁻¹ (score x)
  have hv : Measurable v := (operator J⁻¹).continuous.measurable.comp H.measurable_score
  have hproj (x : X) (t : E) : ⟪v x, t⟫ = ⟪score x, operator J⁻¹ t⟫ :=
    operator_inner_comm hinv.isHermitian _ _
  have hvar (t : E) : Var[fun x ↦ ⟪v x, t⟫; ν] = ⟪operator J⁻¹ t, t⟫ := by
    simp_rw [hproj]
    rw [H.variance, hmid, real_inner_comm t]
  have hZmean (t : E) : (∫ x, ⟪(id : E → E) x, t⟫ ∂Q) = 0 := by
    have he : (fun x : E ↦ ⟪id x, t⟫) = (innerSL ℝ t : E → ℝ) :=
      funext fun x ↦ real_inner_comm t x
    rw [he]
    calc
      _ = innerSL ℝ t (∫ x : E, id x ∂Q) :=
        (innerSL ℝ t).integral_comp_comm (φ := id) IsGaussian.integrable_id
      _ = 0 := by rw [integral_id_multivariateGaussian']; exact map_zero _
  have hZvar (t : E) : Var[fun x ↦ ⟪(id : E → E) x, t⟫; Q] = ⟪operator J⁻¹ t, t⟫ := by
    have hi : MemLp (id : E → E) 2 Q := IsGaussian.memLp_two_id
    have he : (fun x : E ↦ ⟪id x, t⟫) = (fun x : E ↦ ⟪t, x⟫) :=
      funext fun x ↦ real_inner_comm t x
    rw [he]
    rw [← covarianceBilin_self hi, covarianceBilin_multivariateGaussian hinv.posSemidef,
      ← inner_toEuclideanCLM]
    exact real_inner_comm _ _
  have hclt := iid_vector_clt (X := fun n ω ↦ v (sample.obs n ω)) (Z := id) (Q := Q)
    (sample.independent.comp (fun _ ↦ v) (fun _ ↦ hv))
    (fun n ↦ (sample.identDistrib n 0).comp hv)
    IsGaussian.hasGaussianLaw_id
    (fun t ↦ by
      simp_rw [hproj]
      exact (sample.law 0).memLp_comp (H.square_integrable _))
    (fun t ↦ by
      simp_rw [hproj]
      exact ((sample.law 0).integral_comp (H.square_integrable _).aestronglyMeasurable).trans
        (H.centered _))
    hZmean
    (fun t ↦ by
      rw [hZvar t, ← hvar t]
      have hm : Measurable (fun x ↦ ⟪v x, t⟫) := by fun_prop
      have hmeas : AEMeasurable (fun ω ↦ ⟪v (sample.obs 0 ω), t⟫) P :=
        hm.comp_aemeasurable (sample.law 0).aemeasurable
      rw [← covariance_self hmeas,
        (sample.law 0).covariance_fun_comp hm.aemeasurable hm.aemeasurable,
        covariance_self hm.aemeasurable])
  have hCLT : TendstoInDistribution
      (fun n ω ↦ operator J⁻¹ (normalizedScore sample score n ω)) atTop id (fun _ ↦ P) Q :=
    hclt.congr (fun n ↦ ae_of_all P fun ω ↦ by
      simp [normalizedScore, v, map_smul, map_sum]) (ae_of_all Q fun _ ↦ rfl)
  obtain ⟨hlinear, hcons, hdist⟩ := concave_mle_limit H' m hmax hCLT
  exact ⟨hlinear, hcons, H.posDef, hdist⟩

end Asymptotics

end
