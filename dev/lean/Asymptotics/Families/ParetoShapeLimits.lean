module

public import Asymptotics.Families.ParetoShapeGlobal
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
open ParetoJointTransfer (region)
open ParetoJointLocal (inverse_entry)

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
    (freeInformation p (ParetoJointTransfer.Free.embedding .shape))⁻¹ 0 0 = shapeVariance p := by
  rw [inverse_entry _ (freeMoments hp (ParetoJointTransfer.Free.embedding .shape)).posDef]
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
        (gaussianReal 0 (shapeVariance p).toNNReal)) :=
  inputs.critical_limit hp ha (shape_variance hp) t s m hm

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
        (gaussianReal 0 (shapeVariance p).toNNReal)) :=
  inputs.fractional_limit hp ha ha2 (shape_variance hp) t s m hm

end Asymptotics.ParetoShapeGlobal
end
