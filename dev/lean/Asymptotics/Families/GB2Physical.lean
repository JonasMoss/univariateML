module

public import Asymptotics.Families.GB2LogLaw

set_option linter.style.header false

/-! # Common physical GB2 parameters and log density

Both the one-sided and double Pareto experiments use this same
parameter order and the log-excess Jacobian.

## Deviations

The minimum is held. The likelihood is evaluated on observations
strictly above it, with domain checks in the individual experiments.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Edge
noncomputable section

/-- Power a, shapes p and q, and scale b. -/
abbrev Physical := ℝ × ℝ × ℝ × ℝ

def positivePhysical (v : Physical) : Prop :=
  0 < v.1 ∧ 0 < v.2.1 ∧ 0 < v.2.2.1 ∧ 0 < v.2.2.2

def logExcessDensity (p : Physical) (μ x : ℝ) :=
  GB2LogLaw.logDensity (log p.2.2.2) p.1 p.2.1 p.2.2.1 (log (x-μ)) - log (x-μ)

end
end Asymptotics.GB2Edge
end
