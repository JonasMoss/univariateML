module

public import Asymptotics.Families.ParetoScaleGlobal
public import Asymptotics.Families.ParetoScaleCurvature
public import Asymptotics.Families.ParetoScaleTransfer
public import Asymptotics.Families.ParetoScaleLocal
public import Asymptotics.Families.ParetoScaleInformation

set_option linter.style.header false

/-!
# Independent endpoint and scale limits for global Pareto fits

The outward local optimizer and any physical global optimizer agree
after reflection, on events of probability tending to one. The scale
error keeps its root-n normalization in both nonregular regimes.

## Deviations

Only the threshold and scale are free. The lower exponent lies in
(1, 2]. The rule may fail to maximize on exceptional samples whose
probability tends to zero. The regular regime is in ParetoScaleGlobal.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMoving ParetoClanMixed ParetoClanCriticalJoint ParetoClanFractionalScore
open ParetoThresholdGlobal (excesses)

open ParetoJointLocal (project_product inverse_entry)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

/-- The variance for physical scale in either mixed-rate experiment. -/
@[expose] noncomputable def scaleVariance (p : GB2.Parameter) :=
  (p 1 + p 2 + 1) * p 3 ^ 2 / (p 0 ^ 2 * p 1 * p 2)

theorem scale_variance (hp : p ∈ GB2.domain) :
    (freeInformation p scaleIndex)⁻¹ 0 0 = scaleVariance p := by
  rw [inverse_entry _ (freeMoments hp scaleIndex).posDef]
  change (GB2.information p 3 3)⁻¹ = _
  rw [GB2.scale_information hp, inv_div]
  rfl

/-- At exponent two the endpoint and scale have independent Gaussian
limits with different normalizations. -/
theorem critical_limit (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    TendstoInDistribution (fun n ω ↦
      (Endpoint.criticalRate n * ((m.estimate n ω).1 - t),
        sqrt (n : ℝ) * ((m.estimate n ω).2 - p 3))) atTop id (fun _ ↦ P)
      ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
        (gaussianReal 0 (scaleVariance p).toNNReal)) := by
  have ha1 : 1 < p 0 * p 1 := by linarith
  obtain ⟨x, hl, hx⟩ := critical_local hp ha (excesses t p s)
  have h := reflected_limit p t s m hm (global_consistent hp ha1 t s m hm)
    (fun {_ _} ↦ outward_agreement hp ha1 ha.le (excesses t p s))
    Endpoint.criticalRate_atTop hl hx
  simpa only [gaussianReal_map_neg, neg_zero, scale_variance hp] using
    project_product (freeMoments hp scaleIndex).posDef h

/-- The Poisson root changes sign for the lower endpoint. The scale
uses the information for a fixed endpoint and is independent of the root. -/
theorem fractional_limit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (ha2 : p 0 * p 1 < 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ExactMaximum P (extendedTotal s (criterion p)) region m) :
    let := Endpoint.poissonLaw_probability (exponent p)
    TendstoInDistribution (fun n ω ↦
      (rate p n * ((m.estimate n ω).1 - t), sqrt (n : ℝ) * ((m.estimate n ω).2 - p 3)))
      atTop id (fun _ ↦ P)
      (((Endpoint.poissonLaw (exponent p)).map (fun z ↦ -Endpoint.poissonRoot (exponent p) z)).prod
        (gaussianReal 0 (scaleVariance p).toNNReal)) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let := (Measure.isProbabilityMeasure_map_iff
    (Endpoint.measurable_poissonRoot (exponent p)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (exponent p)))
  obtain ⟨x, hl, hx⟩ := fractional_local hp ha ha2 (excesses t p s)
  have h := reflected_limit p t s m hm (global_consistent hp ha t s m hm)
    (fun {_ _} ↦ outward_agreement hp ha ha2.le (excesses t p s))
    (Edge.scale_tendsto (edge_law hp)) hl hx
  have h' := project_product (freeMoments hp scaleIndex).posDef h
  rw! [Measure.map_map continuous_neg.measurable
    (Endpoint.measurable_poissonRoot (exponent p))] at h'
  rw! [scale_variance hp] at h'
  exact h'

end Asymptotics.ParetoScaleGlobal
end
