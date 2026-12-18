module

public import Asymptotics.Local.Likelihood
public import Asymptotics.Basic.Gaussian

set_option linter.style.header false

/-! # Gaussian efficiency by the local score route -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "operator" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

/-- A scalar-projection moment interface for the covariance of the score.
The expected Hessian must agree with the negative score information. Any
consistent sequence with an `o_P(1)` root-`n` score at the estimate is
efficient. -/
theorem LocalLikelihood.efficient_of_small_score {sample : IIDSample P ν}
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (m : EstimatorSequence Ω E)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (hmean : (∫ x, H x p.truth ∂ν) = -operator J)
    (hscore : Measurable (fun x ↦ g x p.truth))
    (hsquare : ∀ t : E, MemLp (fun x ↦ ⟪g x p.truth, t⟫) 2 ν)
    (hcenter : ∀ t : E, (∫ x, ⟪g x p.truth, t⟫ ∂ν) = 0)
    (hvariance : ∀ t : E, Var[fun x ↦ ⟪g x p.truth, t⟫; ν] = ⟪operator J t, t⟫)
    (hcons : Consistent P m.estimate p.truth)
    (hfitScore : TendstoInMeasure P
      (fun n ω ↦ normalizedScore sample (fun x ↦ g x (m.estimate n ω)) n ω)
      atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      operator J⁻¹ (normalizedScore sample (fun x ↦ g x p.truth) n ω))
      atTop (fun _ ↦ 0) ∧ Efficient P m.estimate p.truth J := by
  have hunit := (Matrix.isUnit_iff_isUnit_det J).mp hJ.isUnit
  have hmid (x : E) : operator J (operator J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv J hunit, map_one]
    rfl
  have hleft (x : E) : operator J⁻¹ (operator J x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.nonsing_inv_mul J hunit, map_one]
    rfl
  let T : E ≃L[ℝ] E := ContinuousLinearEquiv.equivOfInverse (operator J) (operator J⁻¹) hleft hmid
  have hCLT := (ScoreMoments.mk hJ hscore hsquare hcenter hvariance)
    |>.inverse_information_clt sample
  obtain ⟨hexp, hdist⟩ := h.mle_limit_of_small_score sample m T hmean hcons hfitScore hCLT
  exact ⟨hexp, hJ, hdist⟩

/-- The exact-maximizer case of `LocalLikelihood.efficient_of_small_score`. -/
theorem LocalLikelihood.efficient {sample : IIDSample P ν} {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {H : X → E → E →L[ℝ] E}
    (h : LocalLikelihood (ν := ν) p ℓ g H) (m : EstimatorSequence Ω E)
    {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef)
    (hmean : (∫ x, H x p.truth ∂ν) = -operator J)
    (hscore : Measurable (fun x ↦ g x p.truth))
    (hsquare : ∀ t : E, MemLp (fun x ↦ ⟪g x p.truth, t⟫) 2 ν)
    (hcenter : ∀ t : E, (∫ x, ⟪g x p.truth, t⟫ ∂ν) = 0)
    (hvariance : ∀ t : E, Var[fun x ↦ ⟪g x p.truth, t⟫; ν] = ⟪operator J t, t⟫)
    (hcons : Consistent P m.estimate p.truth)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ IsMaxOn
      (sampleLogLikelihood sample ℓ n ω) p.domain (m.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      operator J⁻¹ (normalizedScore sample (fun x ↦ g x p.truth) n ω))
      atTop (fun _ ↦ 0) ∧ Efficient P m.estimate p.truth J :=
  h.efficient_of_small_score m hJ hmean hscore hsquare hcenter hvariance hcons
    (h.normalized_fit_score_small_of_max sample m hcons hmax)

end Asymptotics

end
