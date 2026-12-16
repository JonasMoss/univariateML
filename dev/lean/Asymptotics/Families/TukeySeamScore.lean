module

public import Asymptotics.Families.TukeySeamRank

set_option linter.style.header false

/-! # Quantile coordinates for the Tukey likelihood score

The flux is the parameter derivative of the quantile divided by its
probability derivative. Its negative probability derivative gives the
directional score.

## Deviations

Both expressions are intended for interior probability arguments.
-/

@[expose] public section

open Real Set
open UnivariateML.TLHeldScale (Q)
namespace Asymptotics.TukeyLambdaRegular.Seam

noncomputable def tangent (p v : V) (u : ℝ) :=
  v 0 + v 1 * Q (p 2) u + p 1 * v 2 * jet 1 (p 2) u

noncomputable def flux (p v : V) (u : ℝ) :=
  tangent p v u / (p 1 * jac (p 2) u)

noncomputable def score (p v : V) (u : ℝ) :=
  -(v 1 / p 1 + v 2 * (jacL (p 2) u / jac (p 2) u)) +
    jacU (p 2) u / jac (p 2) u ^ 2 * (tangent p v u / p 1)

end Asymptotics.TukeyLambdaRegular.Seam
