module

public import Asymptotics.Families.TukeySeamScore

set_option linter.style.header false

/-! # Mixed log likelihood derivatives in Tukey quantile coordinates

Divide derivatives of the physical quantile by its positive probability
derivative. The resulting ratios make the cancellations at a moving
endpoint explicit.

## Deviations

The formulas have their statistical meaning on the open probability interval.
-/

@[expose] public section

open Real Set
namespace Asymptotics.TukeyLambdaRegular.Seam

noncomputable def jacLL (l u : ℝ) :=
  u^(l-1) * log u ^ 2 + (1-u)^(l-1) * log (1-u) ^ 2

noncomputable def jacLU (l u : ℝ) :=
  (u^(l-2) - (1-u)^(l-2)) + (l-1) * (u^(l-2) * log u - (1-u)^(l-2) * log (1-u))

noncomputable def jacUU (l u : ℝ) :=
  (l-1)*(l-2)*(u^(l-3) + (1-u)^(l-3))

noncomputable def ratioA (p v : V) (u : ℝ) :=
  v 1 / p 1 + v 2 * (jacL (p 2) u / jac (p 2) u)

noncomputable def ratioB (p : V) (u : ℝ) := jacU (p 2) u / jac (p 2) u

noncomputable def ratioC (p v : V) (u : ℝ) :=
  v 1 / p 1 * ratioB p u + v 2 * (jacLU (p 2) u / jac (p 2) u)

noncomputable def ratioD (p : V) (u : ℝ) := jacUU (p 2) u / jac (p 2) u

noncomputable def ratioAA (p v w : V) (u : ℝ) :=
  (v 1 * w 2 + w 1 * v 2) / p 1 * (jacL (p 2) u / jac (p 2) u) +
  v 2 * w 2 * (jacLL (p 2) u / jac (p 2) u)

noncomputable def flux₂ (p v w : V) (u : ℝ) :=
  ((v 1 * w 2 + w 1 * v 2) * jet 1 (p 2) u + p 1 * v 2 * w 2 * jet 2 (p 2) u) /
    (p 1 * jac (p 2) u)

noncomputable def curvature (p v w : V) (u : ℝ) :=
  ratioA p v u * ratioA p w u - ratioAA p v w u +
  (ratioC p v u - 2 * ratioB p u * ratioA p v u) * flux p w u +
  (ratioC p w u - 2 * ratioB p u * ratioA p w u) * flux p v u +
  (2 * ratioB p u ^ 2 - ratioD p u) * flux p v u * flux p w u + ratioB p u * flux₂ p v w u

noncomputable def boundary (p v w : V) (u : ℝ) :=
  ratioA p v u * flux p w u + ratioA p w u * flux p v u -
    ratioB p u * flux p v u * flux p w u - flux₂ p v w u

theorem score_ratio (p v : V) (u : ℝ) :
    score p v u = -(ratioA p v u) + ratioB p u * flux p v u := by
  simp only [score, ratioA, ratioB, flux, div_eq_mul_inv, mul_inv]
  ring

end Asymptotics.TukeyLambdaRegular.Seam
