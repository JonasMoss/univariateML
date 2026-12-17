module

public import Asymptotics.Families.NIGLevyProfileIid

set_option linter.style.header false

/-! # Approximate tempering on a fitted Lévy base

## Deviations

The near-optimality comparison uses the contrast over zero rate.
It is required only when the shifted sample average is positive.
Interpreting it as a likelihood comparison at zero noise also needs
all distances to the fitted threshold to be positive.
-/

@[expose] public section
namespace Asymptotics.NIGLevyProfile

/-- The total tempering contrast is within 1/n of its profiled value. -/
def nearly {n : ℕ} (y : Fin n → ℝ) (b : Base) (a : ℝ) : Prop :=
  0 < b.1 ∧ 0 ≤ b.2.2 ∧ a ∈ domain b.2.2 ∧
    (0 < average (fun i ↦ y i - b.2.1) →
      let w := average (fun i ↦ y i - b.2.1)
      n * gain b.1 b.2.2 w ≤ n * contrast b.1 b.2.2 w a + (n:ℝ)⁻¹)

end Asymptotics.NIGLevyProfile
