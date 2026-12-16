module

public import Asymptotics.Families.EdgeBoundFamilies

set_option linter.style.header false

/-! # Approximate tangent comparisons for a held moment

The finite window keeps the support contact fixed while lifting each candidate
shape to the moment constraint. The error records the distance to its tangent.

## Deviations

The trial includes a separate indicator of exact shape contact.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

/-- Comparison and local curvature conditions for one fitted moment restriction. -/
def LineGood {B δ : ℝ} (v m : ℝ) (q : JointParam) (R C e : ℝ) (p : BoundField B δ)
    (t : BoundTrial B δ) (k : unitInterval) : Prop :=
  dist (boundReg t) ((boundReg t 1) • q) ≤ e ∧
  (v = m → 0 ≤ boundReg t 1) ∧
  (∀ u : ℝ, |u| ≤ R → (v = m → 0 ≤ u) → ∀ j : BoundTrial B δ, ∃ w : BoundTrial B δ,
    boundEdge w = boundEdge j ∧ dist (boundReg w) (u • q) ≤ e ∧ p.2 w ≤ p.2 t) ∧
  ((k.val = 1 ∧ v = m ∧ boundReg t 1 = 0) ∨
    (k.val = 0 ∧ (v = m → ∀ u ∈ Icc (0 : ℝ) 1, ∃ w : BoundTrial B δ,
      boundEdge w = boundEdge t ∧ dist (boundReg w) ((boundReg t 1 + u) • q) ≤ e ∧
      p.2 t - C * u^2 ≤ p.2 w)))
end Asymptotics.ThinEdge
