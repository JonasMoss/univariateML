module

public import Asymptotics.Basic.LindebergReplace

set_option linter.style.header false

/-! # One-dimensional factors for smooth Lindeberg tests

A scalar expansion with simultaneous first, second and third order
errors is stable under taking products in distinct coordinates.

## Deviations

The estimates are global. No measurability of the coefficients as
functions of the expansion point is assumed.
-/

@[expose] public section
namespace Asymptotics.LindebergReplace

structure ScalarTest (f : ℝ → ℝ) (K : ℝ) : Prop where
  measurable : Measurable f
  bounded : ∀ x, |f x| ≤ 1
  nonneg : 0 ≤ K
  expansion : ∀ z : ℝ, ∃ l q : ℝ, |l| ≤ K ∧ |q| ≤ K ^ 2 ∧ ∀ u : ℝ,
    |f (z + u) - f z| ≤ K * |u| ∧
    |f (z + u) - (f z + l * u)| ≤ K ^ 2 * |u| ^ 2 ∧
    |f (z + u) - (f z + l * u + q * u ^ 2)| ≤ K ^ 3 * |u| ^ 3

end Asymptotics.LindebergReplace
end
