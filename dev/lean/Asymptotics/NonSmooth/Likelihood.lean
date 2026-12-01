module

public import Asymptotics.Convex.Expansion
public import Asymptotics.Convex.Gaussian

set_option linter.style.header false

/-! # Concave likelihoods with one-observation remainder moments -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix

namespace Asymptotics

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "operator" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

/-- A concave likelihood with a centered score and a quadratic expected remainder
at the root-sample-size scale. The summed remainder variance vanishes. -/
structure NonSmoothConcaveLikelihood (parameter : InteriorPoint E) (logDensity : X → E → ℝ)
    (score : X → E) (J : Matrix (Fin d) (Fin d) ℝ) : Prop
    extends ScoreMoments ν score J where
  concave : ∀ x, ConcaveOn ℝ parameter.domain (logDensity x)
  measurable_remainder : ∀ (h : E) (n : ℕ), Measurable
    (likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h))
  remainder_memLp : ∀ (h : E) (n : ℕ), MemLp
    (likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h)) 2 ν
  mean_limit : ∀ h : E, Tendsto (fun n : ℕ ↦ (n : ℝ) *
    ∫ x, likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h) x ∂ν)
    atTop (𝓝 (⟪operator J h, h⟫ / 2))
  variance_limit : ∀ h : E, Tendsto (fun n : ℕ ↦ (n : ℝ) *
    Var[likelihoodRemainder logDensity score parameter.truth
      ((Real.sqrt (n : ℝ))⁻¹ • h); ν]) atTop (𝓝 0)

/-- Independent summation supplies the sample-level expansion. -/
theorem NonSmoothConcaveLikelihood.toRegular
    {parameter : InteriorPoint E} {logDensity : X → E → ℝ} {score : X → E}
    {J : Matrix (Fin d) (Fin d) ℝ}
    (H : NonSmoothConcaveLikelihood (ν := ν) parameter logDensity score J)
    (sample : IIDSample P ν) :
    RegularConcaveLikelihood sample parameter logDensity score J where
  toScoreMoments := H.toScoreMoments
  concave := H.concave
  pointwise h := likelihood_pointwise_of_moments sample _ _ _ _
    (H.measurable_remainder h) (H.remainder_memLp h) (H.mean_limit h) (H.variance_limit h)

/-- Every measurable maximizing sequence has the inverse-information expansion
and the efficient Gaussian limit. -/
theorem NonSmoothConcaveLikelihood.mle_limit
    {sample : IIDSample P ν} {parameter : InteriorPoint E}
    {logDensity : X → E → ℝ} {score : X → E} {J : Matrix (Fin d) (Fin d) ℝ}
    (H : NonSmoothConcaveLikelihood (ν := ν) parameter logDensity score J)
    (m : EstimatorSequence Ω E)
    (hmax : MaximizesInProbability sample logDensity parameter.domain m) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        operator J⁻¹ (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧ Efficient P m.estimate parameter.truth J :=
  (H.toRegular sample).mle_limit m hmax

end Asymptotics

end
