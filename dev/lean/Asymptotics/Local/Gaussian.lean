module

public import Asymptotics.Local.Likelihood
public import Mathlib.Analysis.CStarAlgebra.Matrix

import Mathlib.Probability.Distributions.Gaussian.Fernique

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

private theorem operator_inner_comm {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.IsHermitian)
    (x y : E) : ⟪operator J x, y⟫ = ⟪x, operator J y⟫ := by
  rw [← ContinuousLinearMap.adjoint_inner_left, ← ContinuousLinearMap.star_eq_adjoint,
    ← map_star]
  rw [show star J = J from hJ.eq]

/-- A scalar-projection moment interface for the covariance of the score.
The expected Hessian must agree with the negative score information. -/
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
      (fun θ ↦ ∑ i ∈ Finset.range n, ℓ (sample.obs i ω) θ) p.domain (m.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p.truth n ω -
      operator J⁻¹ ((Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, g (sample.obs i ω) p.truth))
      atTop (fun _ ↦ 0) ∧ Efficient P m.estimate p.truth J := by
  let score (x : X) := g x p.truth
  have hinv := Matrix.posDef_inv_iff.mpr hJ
  have hunit := (Matrix.isUnit_iff_isUnit_det J).mp hJ.isUnit
  have hmid (x : E) : operator J (operator J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv J hunit, map_one]
    rfl
  have hleft (x : E) : operator J⁻¹ (operator J x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.nonsing_inv_mul J hunit, map_one]
    rfl
  let T : E ≃L[ℝ] E := ContinuousLinearEquiv.equivOfInverse (operator J) (operator J⁻¹) hleft hmid
  let Q := multivariateGaussian (0 : E) J⁻¹
  let v : X → E := fun x ↦ operator J⁻¹ (score x)
  have hv : Measurable v := (operator J⁻¹).continuous.measurable.comp hscore
  have hproj (x : X) (t : E) : ⟪v x, t⟫ = ⟪score x, operator J⁻¹ t⟫ :=
    operator_inner_comm hinv.isHermitian _ _
  have hvar (t : E) : Var[fun x ↦ ⟪v x, t⟫; ν] = ⟪operator J⁻¹ t, t⟫ := by
    simp_rw [hproj]
    rw [hvariance, hmid, real_inner_comm t]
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
      exact (sample.law 0).memLp_comp (hsquare _))
    (fun t ↦ by
      simp_rw [hproj]
      exact ((sample.law 0).integral_comp (hsquare _).aestronglyMeasurable).trans
        (hcenter _))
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
      (fun (n : ℕ) ω ↦ operator J⁻¹
        ((Real.sqrt (n : ℝ))⁻¹ • ∑ i ∈ Finset.range n, score (sample.obs i ω)))
      atTop id (fun _ ↦ P) Q :=
    hclt.congr (fun n ↦ ae_of_all P fun ω ↦ by
      simp [v, map_smul, map_sum]) (ae_of_all Q fun _ ↦ rfl)
  obtain ⟨hexp, hdist⟩ := h.mle_limit sample m T hmean hcons hmax hCLT
  exact ⟨hexp, hJ, hdist⟩

end Asymptotics

end
