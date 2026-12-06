module

public import Asymptotics.LogLocScale.Model
public import Asymptotics.LocScale.Gumbel

set_option linter.style.header false

/-! # Inverse Weibull in shape and physical-scale coordinates -/

public section

open MeasureTheory

namespace Asymptotics.LogLocScale.InvWeibull

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "g" => Gumbel.loss

noncomputable abbrev law := shapeScaleLaw g false
noncomputable abbrev logDensity := shapeScaleLogDensity g false
noncomputable abbrev information := shapeScaleInformation g false

theorem logDensity_eq (y : Positive) {r : V} (hr : r ∈ shapeScaleDomain) :
    logDensity y r = Real.log (r 0) - Real.log (y : ℝ) -
      r 0 * Real.log ((y : ℝ) / r 1) - ((y : ℝ) / r 1) ^ (-r 0) := by
  change shapeScaleLogDensity g false y r = _
  rw [shapeScaleLogDensity_eq g false y hr, Gumbel.loss, sign]
  rw [Real.rpow_def_of_pos (div_pos y.property hr.2)]
  norm_num
  ring_nf

/-- The interior MLE in the dossier's shape and physical-scale coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ shapeScaleDomain) (sample : IIDSample P (law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity shapeScaleDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (information r) :=
  mle_limit_shapeScale false hr (Gumbel.mle_limit ((toLatent_mem false r).mpr hr))
    sample m hmax

end Asymptotics.LogLocScale.InvWeibull

end
