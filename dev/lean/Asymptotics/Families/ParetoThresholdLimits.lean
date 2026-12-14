module

public import Asymptotics.Families.ParetoThresholdTransfer
public import Asymptotics.Families.ParetoClanFractionalFit

set_option linter.style.header false

/-!
# Global Pareto threshold limits at and below exponent two

Apply the agreement theorem to the critical and fractional local fits.
The displacement is outward in the local likelihood. A lower endpoint
estimate has the opposite sign, immaterial only in the Gaussian case.

## Deviations

All coordinates except the threshold are held at truth. These results
use measurable fits maximizing the physical likelihood with probability
tending to one. No preliminary consistency or choice of local root is
assumed. The regular case is in ParetoThresholdRegular.
-/

public section

open Filter Topology Set MeasureTheory ProbabilityTheory
open scoped NNReal
namespace Asymptotics.ParetoThresholdGlobal

open ParetoClanMoving

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter}

private theorem gaussian_reflection {v : ℝ≥0} {X : ℕ → Ω → ℝ}
    (h : TendstoInDistribution X atTop (fun z : ℝ ↦ -id z) (fun _ ↦ P) (gaussianReal 0 v)) :
    TendstoInDistribution X atTop id (fun _ ↦ P) (gaussianReal 0 v) := by
  refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
  have he : (gaussianReal 0 v).map (fun z ↦ -id z) = (gaussianReal 0 v).map id := by
    simp only [id_eq, gaussianReal_map_neg, neg_zero, Measure.map_id]
  have ht := h.tendsto
  rw! [he] at ht
  exact ht

omit [IsProbabilityMeasure P] in
private theorem drop_score {A B C : ℕ → Ω → Prop}
    (h : Tendsto (fun n ↦ P {ω | ¬ (A n ω ∧ B n ω ∧ C n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (A n ω ∧ B n ω)}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun _ ↦ measure_mono fun _ hf ht ↦ hf ⟨ht.1, ht.2.1⟩

/-- At exponent two the variance is the reciprocal of the CDF coefficient. -/
theorem critical_limit (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω ℝ)
    (hm : ExactMaximum P (extendedTotal s (criterion p)) univ m) :
    TendstoInDistribution (fun n ω ↦ Endpoint.criticalRate n * (m.estimate n ω - t))
      atTop id (fun _ ↦ P)
      (gaussianReal 0 ((ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2) / 2)⁻¹).toNNReal) := by
  let d := excesses t p s
  have h := ParetoClanEdgeFit.critical_fit_limit hp ha d
  apply gaussian_reflection
  refine reflected_limit hp (by linarith) t s m hm
    (x := ParetoClanEdgeFit.fit hp ha d) Endpoint.criticalRate_atTop ?_ h
  exact drop_score (ParetoClanEdgeFit.fit_localMax_prob hp ha d)

open ParetoClanFractionalScore

/-- The lower endpoint converges to the negative Poisson score root.
The normalization uses the CDF coefficient. -/
theorem fractional_limit (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1) (ha2 : p 0 * p 1 < 2)
    (t : ℝ) (s : IIDSample P (law t (p 3) (p 0) (p 1) (p 2)))
    (m : EstimatorSequence Ω ℝ)
    (hm : ExactMaximum P (extendedTotal s (criterion p)) univ m) :
    let := Endpoint.poissonLaw_probability (exponent p)
    TendstoInDistribution (fun n ω ↦ rate p n * (m.estimate n ω - t))
      atTop (fun z ↦ -Endpoint.poissonRoot (exponent p) z) (fun _ ↦ P)
      (Endpoint.poissonLaw (exponent p)) := by
  let := Endpoint.poissonLaw_probability (exponent p)
  let d := excesses t p s
  have h := ParetoClanFractionalFit.fractional_fit_limit hp ha ha2 d
  refine reflected_limit hp ha t s m hm (x := ParetoClanFractionalFit.fit hp ha d)
    (Edge.scale_tendsto (edge_law hp)) ?_ h
  have hl := ENNReal.tendsto_ofReal (ParetoClanFractionalFit.fit_localMax_prob hp ha ha2 d)
  simp only [measureReal_def, ENNReal.ofReal_toReal (measure_ne_top _ _), ENNReal.ofReal_zero] at hl
  exact drop_score hl

end Asymptotics.ParetoThresholdGlobal
end
