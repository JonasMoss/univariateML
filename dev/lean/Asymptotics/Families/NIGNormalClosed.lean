module

public import Asymptotics.Families.NIGNormalStraight
public import Asymptotics.Families.NIGNormalPhysical
import Mathlib.Tactic

set_option linter.style.header false

/-! # NIG likelihood on a local closed chart

At zero fourth coordinate the Bessel correction vanishes exactly.

## Deviations

At the face the log formula is used only where the observations are
strictly on the supported side of the threshold.
-/

@[expose] public section
open Set Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation

noncomputable def closedLog (u : V) (x : ℝ) :=
  if u 3 = 0 then proxy u x else actual u x

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def value (m : Mask) (s : IIDSample P (gaussianReal 0 1))
    (n : ℕ) (ω : Ω) (v : V) :=
  ∑ i ∈ Finset.range n, (closedLog (chart m ((√(n:ℝ))⁻¹ • v)) (s.obs i ω) - truth (s.obs i ω))

end Asymptotics.NIGNormalFit
