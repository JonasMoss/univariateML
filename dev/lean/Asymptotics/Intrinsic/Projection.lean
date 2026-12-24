module

public import Mathlib.Analysis.InnerProductSpace.Basic
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Abel

set_option linter.style.header false

/-!
# Selection on scaled Hellinger chords

The fitted chord and the comparison chord need not themselves belong to the
limiting cone. The inequalities track the two approximation errors separately.

## Deviations

Deterministic comparison only. Supply a projected score by its variational
inequality and, for the gain formula, orthogonality to the residual. The
existence of good comparison chords and probabilistic estimates are separate.
-/

public section

open RealInnerProductSpace

namespace Asymptotics.Intrinsic

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- Gaussian quadratic log likelihood at a scaled doubled root displacement. -/
noncomputable def quadratic (g w : E) : ℝ := ⟪g, w⟫ - ‖w‖ ^ 2 / 2

theorem quadratic_gap (g z w : E) :
    quadratic g z - quadratic g w =
      ‖w - z‖ ^ 2 / 2 - ⟪g - z, w - z⟫ := by
  rw [quadratic, quadratic, norm_sub_sq_real, inner_sub_left, inner_sub_right,
    inner_sub_right, real_inner_self_eq_norm_sq, real_inner_comm w z]
  ring

/-- Given a point in the limiting cone near the fitted chord, the
variational inequality controls the error from outer approximation. -/
theorem quadratic_outer {g z w u : E} (hu : ⟪g - z, u - z⟫ ≤ 0) :
    ‖w - z‖ ^ 2 / 2 ≤ quadratic g z - quadratic g w + ‖g - z‖ * ‖w - u‖ := by
  have h := real_inner_le_norm (g - z) (w - u)
  rw [quadratic_gap, show w - z = w - u + (u - z) by abel, inner_add_right]
  linarith only [h, hu]

/-- The cost of approximating the projected score by a feasible chord. -/
theorem quadratic_inner (g z v : E) :
    quadratic g z - quadratic g v ≤ ‖v - z‖ ^ 2 / 2 + ‖g - z‖ * ‖v - z‖ := by
  rw [quadratic_gap]
  linarith only [(abs_le.mp (abs_real_inner_le_norm (g - z) (v - z))).1]

/-- A near-maximizer with a one-sided expansion at the fit and the reverse
bound at one competitor. No uniform expansion outside those points is used. -/
theorem projection_error {g z w u v : E} {fit trial ε slack : ℝ}
    (hu : ⟪g - z, u - z⟫ ≤ 0)
    (hw : fit ≤ quadratic g w + ε)
    (hv : quadratic g v ≤ trial + ε)
    (hnear : trial ≤ fit + slack) :
    ‖w - z‖ ^ 2 ≤ ‖v - z‖ ^ 2 + 2 * ‖g - z‖ * (‖w - u‖ + ‖v - z‖) +
      4 * ε + 2 * slack := by
  linarith only [quadratic_outer (w := w) hu, quadratic_inner g z v, hw, hv, hnear]

/-- For a linear tangent space with the score itself as optimum, outer
approximation is unnecessary. -/
theorem score_error {g w v : E} {fit trial ε slack : ℝ}
    (hw : fit ≤ quadratic g w + ε)
    (hv : quadratic g v ≤ trial + ε)
    (hnear : trial ≤ fit + slack) :
    ‖w - g‖ ^ 2 ≤ ‖v - g‖ ^ 2 + 4 * ε + 2 * slack := by
  simpa using projection_error (u := w) (z := g) (by simp) hw hv hnear

/-- Quantitative Wilks comparison with the squared norm of the projection. -/
theorem gain_error {g z w u v : E} {fit trial ε slack : ℝ}
    (hz : ⟪g - z, z⟫ = 0) (hu : ⟪g - z, u - z⟫ ≤ 0)
    (hw : fit ≤ quadratic g w + ε)
    (hv : quadratic g v ≤ trial + ε)
    (hnear : trial ≤ fit + slack) :
    -(‖v - z‖ ^ 2 + 2 * ‖g - z‖ * ‖v - z‖ + 2 * ε + 2 * slack) ≤
      2 * fit - ‖z‖ ^ 2 ∧
    2 * fit - ‖z‖ ^ 2 ≤ 2 * ‖g - z‖ * ‖w - u‖ + 2 * ε := by
  have he : 2 * quadratic g z = ‖z‖ ^ 2 := by
    rw [inner_sub_left, real_inner_self_eq_norm_sq] at hz
    unfold quadratic
    linarith only [hz]
  constructor
  · linarith only [he, quadratic_inner g z v, hv, hnear]
  · linarith only [he, quadratic_outer (w := w) hu, hw, sq_nonneg ‖w - z‖]

end Asymptotics.Intrinsic

end
