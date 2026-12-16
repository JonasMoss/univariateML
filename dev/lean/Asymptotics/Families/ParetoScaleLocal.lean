module

public import Asymptotics.Families.ParetoScaleBasic
public import Asymptotics.Families.ParetoJointLocal

set_option linter.style.header false

/-!
# Joint Pareto fits in outward displacement and physical scale

Specialize the one-coordinate transfer to the fourth GB2 parameter.

## Deviations

The endpoint and scale are free, with all shapes held. The auxiliary
fits are defined using truth and are only local. The separate agreement
argument transfers their laws to the global physical estimator.
-/

public section

open Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMixed ParetoClanCriticalJoint ParetoClanEdgeScore ParetoClanFractionalScore

local notation "F" => EuclideanSpace ℝ (Fin 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

@[expose] def scaleIndex : Fin 1 ↪ Fin 4 :=
  ⟨fun _ ↦ 3, fun _ _ _ ↦ Subsingleton.elim _ _⟩

private theorem scale_coordinates (p : GB2.Parameter) (n : ℕ) (v : F) :
    scaledNuisance p scaleIndex n v = params p (p 3 + (sqrt (n : ℝ))⁻¹ * v 0) := by
  have he : scaleIndex 0 = 3 := rfl
  ext i
  fin_cases i <;> simp [scaledNuisance, Held.includeCoordinates_apply, he, params]

/-- Critical endpoint and regular scale in outward coordinates. -/
theorem critical_local (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 2)
    (s : IIDSample P (ParetoClanMoving.law 0 (p 3) (p 0) (p 1) (p 2))) :
    ∃ x : ℕ → Ω → ℝ × ℝ,
      Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧ (∀ i : Fin n, 0 < s.obs i ω + (x n ω).1) ∧
        IsLocalMax (outward p (fun i : Fin n ↦ s.obs i ω)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦
        (Endpoint.criticalRate n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - p 3)))
        atTop (fun y : ℝ × F ↦ (y.1, y.2 0)) (fun _ ↦ P)
        ((gaussianReal 0 (critCoefficient p)⁻¹.toNNReal).prod
          (multivariateGaussian 0 (freeInformation p scaleIndex)⁻¹)) := by
  exact ParetoJointLocal.critical_local scaleIndex (params p) (scale_coordinates p) hp ha s

/-- Poisson score root and independent Gaussian scale in outward coordinates. -/
theorem fractional_local (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (ha2 : p 0 * p 1 < 2)
    (s : IIDSample P (ParetoClanMoving.law 0 (p 3) (p 0) (p 1) (p 2))) :
    let := Endpoint.poissonLaw_probability (exponent p)
    let L := (Endpoint.poissonLaw (exponent p)).map (Endpoint.poissonRoot (exponent p))
    ∃ x : ℕ → Ω → ℝ × ℝ,
      Tendsto (fun n ↦ P {ω | ¬ (0 < (x n ω).2 ∧ (∀ i : Fin n, 0 < s.obs i ω + (x n ω).1) ∧
        IsLocalMax (outward p (fun i : Fin n ↦ s.obs i ω)) (x n ω))}) atTop (𝓝 0) ∧
      TendstoInDistribution (fun n ω ↦
        (rate p n * (x n ω).1, sqrt (n : ℝ) * ((x n ω).2 - p 3)))
        atTop (fun y : ℝ × F ↦ (y.1, y.2 0)) (fun _ ↦ P)
        (L.prod (multivariateGaussian 0 (freeInformation p scaleIndex)⁻¹)) := by
  exact ParetoJointLocal.fractional_local scaleIndex (params p) (scale_coordinates p) hp ha ha2 s

end Asymptotics.ParetoScaleGlobal
end
