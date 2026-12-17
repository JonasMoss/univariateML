module

public import Asymptotics.Families.NIGIGLocal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixing the inverse-alpha coordinate in the IG likelihood chart

The other three coordinates of the scaled parameter are unchanged.

## Deviations

This is the four-dimensional, all-free chart at positive-rate IG truth.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGScoreMoments

noncomputable def setNoise (v : V) (d : ℝ) : V :=
  WithLp.toLp 2 ![v 0, v 1, v 2, d]

@[simp] theorem setNoise_self (v : V) : setNoise v (v 3) = v := by
  ext i
  fin_cases i <;> rfl

theorem continuous_setNoise : Continuous (fun z : V × ℝ ↦ setNoise z.1 z.2) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

end Asymptotics.NIGIGExpansion
