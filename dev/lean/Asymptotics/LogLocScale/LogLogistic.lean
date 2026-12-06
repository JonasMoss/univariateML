module

public import Asymptotics.LogLocScale.Model
public import Asymptotics.Families.Logistic

set_option linter.style.header false

/-! # Log-logistic in shape and physical-scale coordinates -/

public section

open MeasureTheory

namespace Asymptotics.LogLocScale.LogLogistic

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "g" => UnivariateML.LocScaleInstances.logisticLoss

noncomputable abbrev law := shapeScaleLaw g false
noncomputable abbrev logDensity := shapeScaleLogDensity g false
noncomputable abbrev information := shapeScaleInformation g false

theorem logDensity_eq (y : Positive) {r : V} (hr : r ∈ shapeScaleDomain) :
    logDensity y r = Real.log (r 0) - Real.log (y : ℝ) +
      r 0 * Real.log ((y : ℝ) / r 1) -
        2 * Real.log (1 + ((y : ℝ) / r 1) ^ (r 0)) := by
  change shapeScaleLogDensity g false y r = _
  rw [shapeScaleLogDensity_eq g false y hr, UnivariateML.LocScaleInstances.logisticLoss, sign]
  rw [Real.rpow_def_of_pos (div_pos y.property hr.2)]
  simp only [Bool.false_eq_true, ite_false, one_mul]
  let z := r 0 * Real.log ((y : ℝ) / r 1)
  have he : 1 + Real.exp (-z) = (1 + Real.exp z) / Real.exp z := by
    rw [Real.exp_neg]
    field_simp
    exact add_comm _ _
  have hl : Real.log (1 + Real.exp (-z)) = Real.log (1 + Real.exp z) - z := by
    rw [he, Real.log_div (by positivity) (Real.exp_pos _).ne', Real.log_exp]
  change _ - (z + 2 * Real.log (1 + Real.exp (-z))) - _ =
    _ - _ + z - 2 * Real.log (1 + Real.exp (Real.log ((y : ℝ) / r 1) * r 0))
  rw [hl, mul_comm (Real.log ((y : ℝ) / r 1)) (r 0)]
  change _ - (z + 2 * (Real.log (1 + Real.exp z) - z)) - _ =
    _ - _ + z - 2 * Real.log (1 + Real.exp z)
  ring

/-- The interior MLE in the dossier's shape and physical-scale coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ shapeScaleDomain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity shapeScaleDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) :=
  mle_limit_shapeScale false hr (Logistic.mle_limit ((toLatent_mem false r).mpr hr))
    sample m hmax

end Asymptotics.LogLocScale.LogLogistic

end
