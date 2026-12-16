module

public import Asymptotics.Families.GEVLocationContact

set_option linter.style.header false

/-!
# Profiling the distance scale in the GEV model

For exponent b and endpoint displacement u the optimum distance scale
is the power mean of the shifted distances. The objective includes the
exact gain over evaluating the log likelihood at the reference scale a.

## Deviations

Use this formula only on the feasible negative-shape chart, with
positive power mean. The contact convention allows zero gaps at b = 1.
-/

@[expose] public section

open Real

namespace Asymptotics.Endpoint.GEV.UnitFull

variable {n : ℕ}

noncomputable def moment (D : Fin n → ℝ) (a u b : ℝ) :=
  (∑ i, ((D i + u)/a) ^ b) / n

noncomputable def objective (D : Fin n → ℝ) (a u b : ℝ) :=
  (∑ i, UnitLocation.term a (D i + u) 0 b) +
    n * (moment D a u b - 1 - log (moment D a u b))

noncomputable def gain (D : Fin n → ℝ) (a m u b : ℝ) :=
  2 * (objective D a u b - objective D a (-m) 1)

end Asymptotics.Endpoint.GEV.UnitFull

end
