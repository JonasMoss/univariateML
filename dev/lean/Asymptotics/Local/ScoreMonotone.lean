module

public import Asymptotics.Convex.Quadratic
public import Mathlib.Analysis.CStarAlgebra.Matrix
public import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-!
# Strong monotonicity of a negative score

A fixed positive definite information matrix gives one tolerance for the
derivative error and a matching lower bound for the negative score increment
on any convex set where the error stays within tolerance.

## Deviations

The derivative is an ambient derivative at each point of the convex set.
The bound does not assume that the score vanishes anywhere.
-/

public section

open scoped InnerProductSpace

namespace Asymptotics

variable {d : ℕ}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)

theorem score_monotone {J : Matrix (Fin d) (Fin d) ℝ} (hJ : J.PosDef) :
    ∃ ε > (0 : ℝ), ∀ (D : Set E) (g : E → E) (H : E → E →L[ℝ] E),
      Convex ℝ D → (∀ z ∈ D, HasFDerivAt g (H z) z) →
      (∀ z ∈ D, ‖H z + op J‖ ≤ ε) →
      ∀ x ∈ D, ∀ y ∈ D, ε * ‖x - y‖ ^ 2 ≤ ⟪g y - g x, x - y⟫_ℝ := by
  have hpos (v : E) (hv : v ≠ 0) : 0 < ⟪op J v, v⟫_ℝ := by
    rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
    simpa using hJ.dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound (op J) hpos
  refine ⟨k / 2, half_pos hk, ?_⟩
  intro D g H hD hd he x hx y hy
  have hmv := hD.norm_image_sub_le_of_norm_hasFDerivWithin_le' (φ := -op J)
    (fun z hz ↦ (hd z hz).hasFDerivWithinAt) (fun z hz ↦ by
      rw [sub_neg_eq_add]
      exact he z hz) hy hx
  rw [neg_apply, sub_neg_eq_add] at hmv
  have h := (real_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right hmv (norm_nonneg (x - y)))
  rw [inner_add_left, ← neg_sub (g y) (g x), inner_neg_left] at h
  linarith only [h, hbound (x - y)]

end Asymptotics

end
