module

public import Asymptotics.Families.ParetoShapeGlobal
public import Asymptotics.Families.ParetoShapeCurvature
public import Asymptotics.Families.ParetoShapeTransfer
public import Asymptotics.Families.ParetoShapeLocal
import Asymptotics.Families.GammaFaceScore

set_option linter.style.header false

/-!
# Independent endpoint and upper shape limits for global Pareto fits

The outward local optimizer and any physical global optimizer agree
after reflection, on events of probability tending to one. The upper shape
error keeps its root-n normalization in both nonregular regimes.

## Deviations

Only the threshold and upper shape are free. The lower exponent lies in
(1, 2]. The rule may fail to maximize on exceptional samples whose
probability tends to zero. The regular regime is in ParetoShapeGlobal.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.ParetoShapeGlobal

open ParetoClanMoving ParetoClanMixed ParetoClanCriticalJoint ParetoClanFractionalScore
open ParetoThresholdGlobal (excesses)

open ParetoJointLocal (project_product inverse_entry)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- The upper-shape information is a difference of trigammas. -/
theorem shape_information (hp : p ∈ GB2.domain) :
    GB2.information p 2 2 = deriv TrGamma.psi (p 2) - deriv TrGamma.psi (p 1 + p 2) := by
  let := GB2.law_isProbabilityMeasure hp
  have h := ParetoClanJoint.nuisance_entry_mean hp 2 2
  simp [GB2.hessianMatrix] at h
  linarith only [h]

/-- The variance for upper shape in either mixed-rate experiment. -/
@[expose] noncomputable def shapeVariance (p : GB2.Parameter) :=
  (deriv TrGamma.psi (p 2) - deriv TrGamma.psi (p 1 + p 2))⁻¹

theorem shape_variance (hp : p ∈ GB2.domain) :
    (freeInformation p shapeIndex)⁻¹ 0 0 = shapeVariance p := by
  rw [inverse_entry _ (freeMoments hp shapeIndex).posDef]
  change (GB2.information p 2 2)⁻¹ = _
  rw [shape_information hp]
  rfl

/-- For Pareto IV the lower beta shape is one. -/
theorem paretoIV_variance (hp : p ∈ GB2.domain) (ho : p 1 = 1) :
    shapeVariance p = p 2 ^ 2 := by
  have hq : 0 < p 2 := hp.2.2.1
  have he : (fun x : ℝ ↦ TrGamma.psi (x + 1)) =ᶠ[𝓝 (p 2)]
      (fun x ↦ TrGamma.psi x + x⁻¹) := by
    filter_upwards [lt_mem_nhds hq] with x hx
    exact GammaFace.psi_add_one hx
  have hl := (TrGamma.analyticAt_psi (add_pos hq zero_lt_one)).differentiableAt.hasDerivAt.comp
    (p 2) ((hasDerivAt_id' (p 2)).add_const 1)
  have hr := ((TrGamma.analyticAt_psi hq).differentiableAt.hasDerivAt.add
    (hasDerivAt_inv hq.ne')).congr_of_eventuallyEq he
  have h := hl.unique hr
  rw [mul_one] at h
  simp [shapeVariance, ho, add_comm (1 : ℝ) (p 2), h]

/-- At exponent two the endpoint and upper shape have independent Gaussian
limits with different normalizations. -/
theorem critical_limit (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    TendstoInDistribution (fun n ω ↦
      (Endpoint.criticalRate n * ((m.estimate n ω).1 - t),
        sqrt (n : ℝ) * ((m.estimate n ω).2 - p 2))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (gaussianReal 0 (shapeVariance p).toNNReal)) := by
  have ha1 : 1 < p 0 * p 1 := by linarith
  obtain ⟨x, hl, hx⟩ := critical_local hp ha (excesses t p s)
  have h := reflected_limit p t s m hm (global_consistent hp ha1 t s m hm)
    (fun {_ _} ↦ outward_agreement hp ha1 ha.le (excesses t p s))
    Endpoint.criticalRate_atTop hl hx
  simpa only [gaussianReal_map_neg, neg_zero, shape_variance hp] using
    project_product (freeMoments hp shapeIndex).posDef h

/-- The Poisson root changes sign for the lower endpoint. The upper shape
uses the information for a fixed endpoint and is independent of the root. -/
theorem fractional_limit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (ha2 : p 0 * p 1 < 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    let := Endpoint.poissonLaw_probability (exponent p)
    TendstoInDistribution (fun n ω ↦
      (rate p n * ((m.estimate n ω).1 - t), sqrt (n : ℝ) * ((m.estimate n ω).2 - p 2)))
      atTop id (fun _ ↦ P)
      (((Endpoint.poissonLaw (exponent p)).map (fun z ↦ -Endpoint.poissonRoot (exponent p) z)).prod
        (gaussianReal 0 (shapeVariance p).toNNReal)) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  obtain ⟨x, hl, hx⟩ := fractional_local hp ha ha2 (excesses t p s)
  have h := reflected_limit p t s m hm (global_consistent hp ha t s m hm)
    (fun {_ _} ↦ outward_agreement hp ha ha2.le (excesses t p s))
    (Edge.scale_tendsto (edge_law hp)) hl hx
  have h' := project_product (freeMoments hp shapeIndex).posDef h
  rw! [Measure.map_map continuous_neg.measurable
    (Endpoint.measurable_poissonRoot (exponent p))] at h'
  rw! [shape_variance hp] at h'
  exact h'

end Asymptotics.ParetoShapeGlobal
end
