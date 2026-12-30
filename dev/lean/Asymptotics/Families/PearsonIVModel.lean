module

public import Asymptotics.Families.PearsonIVRecovery
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The four-parameter Pearson IV sampling law

The mixed model and the exponential family at fixed location and
scale give the same probability measure. In particular the law has
full support and is equivalent to Lebesgue measure.

## Deviations

The probability and smoothness claims concern proper parameters.
The lower bound of one on a fitted power is a separate restriction.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

def law (p : V) : Measure ℝ :=
  volume.withDensity fun x ↦ ENNReal.ofReal (exp (L x p))

variable {p : V}

theorem open_proper : IsOpen proper :=
  (isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous).inter
    (isOpen_lt continuous_const (EuclideanSpace.proj 2).continuous)

theorem law_eq (hp : p ∈ proper) :
    law p = (model (p 0) (σ := p 1) hp.1).law !₂[p 2, p 3] := by
  apply congrArg (fun f : ℝ → ℝ≥0∞ ↦ volume.withDensity f)
  funext x
  rw [logDensity_eq]
  rfl

theorem probability (hp : p ∈ proper) : IsProbabilityMeasure (law p) := by
  rw [law_eq hp]
  exact (model (p 0) (σ := p 1) hp.1).isProbabilityMeasure_law (p := !₂[p 2, p 3]) hp.2

theorem cont_L (p : V) : Continuous (fun x ↦ L x p) := by
  unfold L logDensity tilt
  fun_prop (disch := first | positivity | intro x; positivity)

theorem full (p : V) : volume ≪ law p :=
  withDensity_absolutelyContinuous' ((cont_L p).measurable.exp.ennreal_ofReal.aemeasurable)
    (ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (exp_pos _)).ne')

end
end Asymptotics.PearsonIV.Mixed
end
