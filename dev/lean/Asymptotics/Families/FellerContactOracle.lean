module

public import Asymptotics.Families.ParetoClanMixed
public import Asymptotics.Threshold.JumpJoint

set_option linter.style.header false

/-!
# The unit-power Feller–Pareto minimum and the regular score

The sample minimum and the inverse-information nuisance score at the
true endpoint converge jointly to independent exponential and Gaussian
variables. The single-coordinate version gives the variance in the
original nuisance parameter.

## Deviations

These are oracle scores of the true excesses. Passing to fits on excesses
above the sample minimum requires a separate approximation argument.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped Matrix

namespace Asymptotics.FellerContact

open ParetoClanEdgeScore ParetoClanMixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ} {p : GB2.Parameter}

/-- At unit lower power the coefficient of the density is the CDF slope. -/
theorem unit_cdf_slope (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1) :
    Tendsto (fun x : ℝ ↦ cdf (distanceLaw p) (0 + x) / x) (𝓝[>] 0)
      (𝓝 (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2))) := by
  let : IsProbabilityMeasure (distanceLaw p) :=
    ParetoClanMoving.law_probability 0 hp.1 hp.2.1 hp.2.2.1
  simp only [zero_add, cdf_eq_real]
  have ha' : p 1 * p 0 = 1 := (mul_comm _ _).trans ha
  simpa only [distanceLaw, ha', Real.rpow_one, div_one] using
    ParetoClanEdge.tail_ratio hp.2.2.2 hp.1 hp.2.1 hp.2.2.1

theorem influence_centered (hp : p ∈ GB2.domain) (e : Fin k ↪ Fin 4) :
    (∫ x, influence p e x ∂distanceLaw p) = 0 := by
  let : IsProbabilityMeasure (distanceLaw p) :=
    ParetoClanMoving.law_probability 0 hp.1 hp.2.1 hp.2.2.1
  have h := freeMoments hp e
  apply integral_eq_zero_of_forall_integral_inner_eq_zero ℝ _
    ((influence_memLp hp e).integrable (by norm_num))
  intro v
  simp_rw [real_inner_comm _ v, influence,
    information_inner_comm (Matrix.posDef_inv_iff.mpr h.posDef).isHermitian]
  exact h.centered _

/-- The unit-power analogue of the fractional and critical mixed limits. -/
theorem oracle_joint (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    (e : Fin k ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    let := isProbabilityMeasure_expMeasure
      (show 0 < ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2) from exp_pos _)
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n : ℝ) * Threshold.sampleMin s n w, normalizedScore s (influence p e) n w))
      atTop id (fun _ ↦ P)
      ((expMeasure (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2))).prod
        (multivariateGaussian 0 (freeInformation p e)⁻¹)) := by
  let : IsProbabilityMeasure (distanceLaw p) :=
    ParetoClanMoving.law_probability 0 hp.1 hp.2.1 hp.2.2.1
  have hr : 0 < ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2) := exp_pos _
  simpa only [sub_zero] using Threshold.jump_score_joint s hr (unit_cdf_slope hp ha)
    (influence p e) (influence_measurable hp e) (influence_memLp hp e)
    (influence_centered hp e) (influence_clt hp e s)

/-- With just one nuisance parameter, the variance is the reciprocal of
its diagonal information entry, with the other nuisance parameters held. -/
theorem oracle_scalar_joint (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    (e : Fin 1 ↪ Fin 4) (s : IIDSample P (distanceLaw p)) :
    let := isProbabilityMeasure_expMeasure
      (show 0 < ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2) from exp_pos _)
    TendstoInDistribution
      (fun (n : ℕ) w ↦ ((n : ℝ) * Threshold.sampleMin s n w,
        normalizedScore s (influence p e) n w 0))
      atTop id (fun _ ↦ P)
      ((expMeasure (ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2))).prod
        (gaussianReal 0 ((GB2.information p (e 0) (e 0))⁻¹).toNNReal)) := by
  let r := ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2)
  let := isProbabilityMeasure_expMeasure (show 0 < r from exp_pos _)
  let J := freeInformation p e
  have hJ : J.PosDef := (freeMoments hp e).posDef
  have hinv : J⁻¹ 0 0 = (GB2.information p (e 0) (e 0))⁻¹ := by
    have hmul := congrArg (fun A : Matrix (Fin 1) (Fin 1) ℝ ↦ A 0 0)
      (Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ.isUnit))
    simp only [Matrix.mul_apply, Fin.sum_univ_one, Matrix.one_apply_eq] at hmul
    exact (inv_eq_of_mul_eq_one_right hmul).symm
  let f := Prod.map (id : ℝ → ℝ) (fun v : EuclideanSpace ℝ (Fin 1) ↦ v 0)
  have hf : Continuous f := continuous_id.prodMap (PiLp.continuous_apply 2 _ 0)
  have hmap : ((expMeasure r).prod (multivariateGaussian 0 J⁻¹)).map f =
      (expMeasure r).prod (gaussianReal 0 ((GB2.information p (e 0) (e 0))⁻¹).toNNReal) := by
    have hev := measurePreserving_eval_multivariateGaussian
      (μ := (0 : EuclideanSpace ℝ (Fin 1))) (Matrix.posDef_inv_iff.mpr hJ).posSemidef
      (i := (0 : Fin 1))
    unfold f
    rw [← Measure.map_prod_map _ _ measurable_id hev.measurable, Measure.map_id, hev.map_eq,
      hinv, PiLp.zero_apply]
  have h := (oracle_joint hp ha e s).continuous_comp hf
  refine ⟨h.forall_aemeasurable, measurable_id.aemeasurable, ?_⟩
  have ht := h.tendsto
  rw! [Function.comp_id, hmap] at ht
  rw! [Measure.map_id]
  exact ht

end Asymptotics.FellerContact

end
