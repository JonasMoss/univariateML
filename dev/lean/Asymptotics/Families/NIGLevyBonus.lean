module

public import Asymptotics.Families.NIGLevyBase

set_option linter.style.header false

/-! # Total profiled tempering gain in a shifted Lévy chart

## Deviations

This expression represents the gain when the shifted sample mean is
positive and the base is feasible. Elsewhere it is totalized.
-/

@[expose] public section
open MeasureTheory
namespace Asymptotics.NIGLevyExpansion
open NIGContinuationIGLaw NIGLevyProfile

variable {h : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def bonus (s : IIDSample P (law h 0)) (n : ℕ) (ω : Ω) (u : V) :=
  n * gain (h+u 0) (u 2) (average (fun i ↦ data s n ω i - u 1))

end Asymptotics.NIGLevyExpansion
