module

public import Asymptotics.Basic.LindebergReplace

set_option linter.style.header false

/-! # Ordered second moments in Lindeberg replacement

Monotone products of nonnegative cutoffs admit quadratic expansions
with nonnegative off-diagonal coefficients.

## Deviations

The signs are required for one choice of expansion at each point.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace
noncomputable section

structure PositiveTest {J : Type*} [Fintype J] (F : (J → ℝ) → ℝ) (M C : ℝ) : Prop
    extends SmoothTest F M C where
  positive : ∀ z : J → ℝ, ∃ (l : J → ℝ) (q : J × J → ℝ),
    (∀ p, |q p| ≤ M) ∧ (∀ p, p.1 ≠ p.2 → 0 ≤ q p) ∧ ∀ u : J → ℝ,
      |F (z + u) - (F z + ∑ j, l j * u j + ∑ p, q p * (u p.1 * u p.2))| ≤
        C * (∑ j, |u j|) ^ 3

end
end Asymptotics.LindebergReplace
end
