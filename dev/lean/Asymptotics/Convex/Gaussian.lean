module

public import Asymptotics.Convex.Likelihood
public import Asymptotics.Convex.Quadratic
public import Asymptotics.Basic.Gaussian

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

/-- The moment and expansion hypotheses for an efficient concave MLE.
The variance of each projection is the information quadratic form.
`pointwise` is the stochastic remainder condition at the local scale. -/
structure RegularConcaveLikelihood (sample : IIDSample P ν) (parameter : InteriorPoint E)
    (logDensity : X → E → ℝ) (score : X → E) (J : Matrix (Fin d) (Fin d) ℝ) : Prop
    extends ScoreMoments ν score J where
  concave : ∀ x, ConcaveOn ℝ parameter.domain (logDensity x)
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
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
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
    (information_inner_comm H.posDef.isHermitian x y).trans (real_inner_comm _ _)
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
  have hCLT := H.toScoreMoments.inverse_information_clt sample
  obtain ⟨hlinear, hcons, hdist⟩ := concave_mle_limit H' m hmax hCLT
  exact ⟨hlinear, hcons, H.posDef, hdist⟩

end Asymptotics

end
