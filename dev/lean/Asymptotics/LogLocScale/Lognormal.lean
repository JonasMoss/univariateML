module

public import Asymptotics.LogLocScale.Model
public import Asymptotics.LocScale.Normal

set_option linter.style.header false

/-! # Lognormal asymptotics in meanlog and sdlog coordinates -/

public section

open MeasureTheory

namespace Asymptotics.LogLocScale.Lognormal

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "g" => LocScale.Normal.loss

noncomputable abbrev law := LogLocScale.law g false
noncomputable abbrev logDensity := LogLocScale.logDensity g false
noncomputable abbrev information := LocScale.information g

theorem logDensity_eq (y : Positive) (p : V) :
    logDensity y p = -Real.log (y : ℝ) - Real.log (p 1) -
      ((Real.log (y : ℝ) - p 0) / p 1) ^ 2 / 2 - Real.log (Real.sqrt (2 * Real.pi)) := by
  change LogLocScale.logDensity g false y p = _
  rw [LogLocScale.logDensity, symm_dataEquiv, LocScale.logDensity, LocScale.Normal.loss]
  simp only [sign, Bool.false_eq_true, ite_false, one_mul]
  ring

/-- The interior lognormal MLE in the dossier's `(meanlog, sdlog)` coordinates. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p ∈ LocScale.domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity LocScale.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  mle_limit_of_source false (LocScale.Normal.mle_limit hp) sample m hmax

end Asymptotics.LogLocScale.Lognormal

end
