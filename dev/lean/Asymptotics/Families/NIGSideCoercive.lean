module

public import Asymptotics.Families.NIGSideFit
import Mathlib.Tactic

/-!
# Localization of the regular and gap coordinates together

The radius depends only on bounds for the random linear terms and lower
bounds for the two curvatures. It applies also to a regular displacement
shifted by a change in the gap, as needed when tilt is held.

## Deviations

This deterministic inequality uses an explicit bound on the quadratic
remainder. It makes no assertion about the probability of that bound.
-/

set_option linter.style.header false

public section

open RealInnerProductSpace
namespace Asymptotics.NIGSide

/-- A nonnegative contrast confines both scaled coordinates. -/
theorem coercive {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
    {J : E →L[ℝ] E} (hJ : Face.Information J) {b : ℝ} (hb : 0 < b) (M : ℝ) :
    ∃ R : ℝ, ∀ (z w : E) (r c d A : ℝ),
      ‖z‖ ≤ M → |c| ≤ M → b ≤ d →
      |A + Face.criterion J z w| ≤ hJ.curvature / 4 * ‖w‖ ^ 2 →
      0 ≤ A + c * r - d * r ^ 2 → ‖w‖ ≤ R ∧ ‖r‖ ≤ R := by
  let κ := min (hJ.curvature / 4) b
  have hκ : 0 < κ := lt_min (div_pos hJ.positive (by norm_num)) hb
  refine ⟨2*M/κ, fun z w r c d A hz hc hd hA hgain ↦ ?_⟩
  have hzw := (real_inner_le_norm z w).trans (mul_le_mul_of_nonneg_right hz (norm_nonneg w))
  have hcr : c*r ≤ M*|r| := by
    apply (le_abs_self _).trans
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_right hc (abs_nonneg _)
  have hw := mul_le_mul_of_nonneg_right (show κ ≤ hJ.curvature / 4 from min_le_left _ _)
    (sq_nonneg ‖w‖)
  have hr := mul_le_mul_of_nonneg_right (show κ ≤ d from (min_le_right _ _).trans hd)
    (sq_nonneg r)
  have hsum : κ * (‖w‖^2 + r^2) ≤ M * (‖w‖ + |r|) := by
    unfold Face.criterion at hA
    linarith only [hw, hr, hzw, hcr, hgain, (abs_le.mp hA).2, hJ.lower w]
  have hsq : (‖w‖ + |r|)^2 ≤ 2 * (‖w‖^2 + r^2) := by
    nlinarith only [sq_nonneg (‖w‖ - |r|), sq_abs r]
  have hbound : ‖w‖ + |r| ≤ 2*M/κ := by
    apply (le_div_iff₀ hκ).mpr
    by_contra! h
    have hM : 0 ≤ M := (norm_nonneg _).trans hz
    have hpos : 0 < ‖w‖ + |r| := pos_of_mul_pos_left ((by positivity : 0 ≤ 2*M).trans_lt h) hκ.le
    linarith only [mul_lt_mul_of_pos_right h hpos, mul_le_mul_of_nonneg_left hsq hκ.le, hsum]
  rw [Real.norm_eq_abs]
  exact ⟨(le_add_of_nonneg_right (abs_nonneg _)).trans hbound,
    (le_add_of_nonneg_left (norm_nonneg _)).trans hbound⟩

end Asymptotics.NIGSide
