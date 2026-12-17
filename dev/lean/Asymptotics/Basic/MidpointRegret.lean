module

public import Mathlib.Analysis.InnerProductSpace.PiL2
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Quadratic regret along a segment

A positive quadratic term controls both coordinates even when each score
error grows linearly with the unknown displacement. The second estimate
bounds the radius needed for such errors when the two endpoints share a
fixed first coordinate.

## Deviations

The absorption estimate assumes positive quadratic curvature, and the
segment estimate is in three-dimensional Euclidean coordinates.
-/

public section

open Set

namespace Asymptotics.MidpointRegret

/-- A sufficiently small regret and linear error envelope force both
displacements to lie in the prescribed interval. -/
theorem absorb {ε c B : ℝ} (hε : 0 < ε) (hc : 0 < c) (hB : 0 < B) :
    ∃ δ > (0 : ℝ), ∀ x y e f u Q : ℝ, u ∈ Icc (0 : ℝ) (1 / 2) →
      c * (x^2 + y^2) ≤ Q →
      |e| ≤ δ * (B + |x| + |y|) → |f| ≤ δ * (B + |x| + |y|) →
      (1 - u) * Q + e*x + f*y ≤ 2*δ → |x| ≤ ε ∧ |y| ≤ ε := by
  let δ := min (c / 12) (c * ε^2 / (4 * (2 + B^2)))
  have hδ : 0 < δ := lt_min (by positivity) (by positivity)
  refine ⟨δ, hδ, ?_⟩
  intro x y e f u Q hu hQ he hf h
  let S := x^2 + y^2
  have hS : 0 ≤ S := by unfold S; positivity
  have hcurv : c / 2 * S ≤ (1 - u) * Q := by
    rw [div_mul_eq_mul_div]
    have hn := mul_nonneg hc.le hS
    have hq : 0 ≤ Q := hn.trans hQ
    linarith only [hQ, mul_le_mul_of_nonneg_right hu.2 hq]
  have herr : -(e*x) - f*y ≤ δ * (B^2 + 3*S) := by
    have h₁ : -(e*x) ≤ δ * (B + |x| + |y|) * |x| := (neg_le_abs (e*x)).trans (by
      rw [abs_mul]; exact mul_le_mul_of_nonneg_right he (abs_nonneg x))
    have h₂ : -(f*y) ≤ δ * (B + |x| + |y|) * |y| := (neg_le_abs (f*y)).trans (by
      rw [abs_mul]; exact mul_le_mul_of_nonneg_right hf (abs_nonneg y))
    calc
      _ ≤ δ * ((B + |x| + |y|) * (|x| + |y|)) := by linarith only [h₁,h₂]
      _ ≤ _ := by
        apply mul_le_mul_of_nonneg_left _ hδ.le
        unfold S
        nlinarith only [sq_nonneg (B - |x|), sq_nonneg (B - |y|),
          sq_nonneg (|x| - |y|), sq_nonneg x, sq_nonneg y, sq_abs x, sq_abs y]
  have hsmall : δ ≤ c / 12 := min_le_left _ _
  have heps := (le_div_iff₀ (by positivity : 0 < 4 * (2 + B^2))).mp
    (show δ ≤ c * ε^2 / (4 * (2 + B^2)) from min_le_right _ _)
  have hbound : S ≤ ε^2 := by
    apply (mul_le_mul_iff_right₀ hc).mp
    linarith only [hcurv, herr, h, heps, mul_le_mul_of_nonneg_right hsmall hS]
  unfold S at hbound
  exact ⟨(sq_le_sq₀ (abs_nonneg x) hε.le).mp (by rw [sq_abs]; linarith [sq_nonneg y]),
    (sq_le_sq₀ (abs_nonneg y) hε.le).mp (by rw [sq_abs]; linarith [sq_nonneg x])⟩

private theorem norm_le (v : EuclideanSpace ℝ (Fin 3)) :
    ‖v‖ ≤ |v 0| + |v 1| + |v 2| := by
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_three]
  nlinarith only [sq_abs (v 0), sq_abs (v 1), sq_abs (v 2),
    mul_nonneg (abs_nonneg (v 0)) (abs_nonneg (v 1)),
    mul_nonneg (abs_nonneg (v 0)) (abs_nonneg (v 2)),
    mul_nonneg (abs_nonneg (v 1)) (abs_nonneg (v 2))]

/-- Bound the segment in terms of the reference endpoint and the two
free components of its displacement. -/
theorem bound {p a θ : EuclideanSpace ℝ (Fin 3)} {u R B : ℝ}
    (hu : u ∈ Icc (0 : ℝ) 1) (hR : 0 ≤ R) (he : p 0 = a 0)
    (h0 : R * |a 0 - θ 0| ≤ B) (h1 : R * |a 1 - θ 1| ≤ B) (h2 : R * |a 2 - θ 2| ≤ B) :
    R * ‖p + u • (a - p) - θ‖ ≤ 3*B + |R * (a 1 - p 1)| + |R * (a 2 - p 2)| := by
  let v := p + u • (a - p) - θ
  have h (i : Fin 3) (hi : R * |a i - θ i| ≤ B) :
      R * |v i| ≤ B + |R * (a i - p i)| := by
    have hv : v i = (a i - θ i) - (1 - u) * (a i - p i) := by
      change p i + u * (a i - p i) - θ i = _
      ring
    rw [hv, abs_mul R, abs_of_nonneg hR]
    apply (mul_le_mul_of_nonneg_left (abs_sub _ _) hR).trans
    rw [mul_add, abs_mul, abs_of_nonneg (sub_nonneg.mpr hu.2)]
    exact add_le_add hi (mul_le_mul_of_nonneg_left
      (mul_le_of_le_one_left (abs_nonneg _) (sub_le_self _ hu.1)) hR)
  have h₀ := h 0 h0
  rw [he, sub_self, mul_zero, abs_zero, add_zero] at h₀
  apply (mul_le_mul_of_nonneg_left (norm_le v) hR).trans
  linarith only [h₀, h 1 h1, h 2 h2]

end Asymptotics.MidpointRegret
