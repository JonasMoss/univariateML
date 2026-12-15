module

public import Asymptotics.Face.Halfspace

set_option linter.style.header false

/-!
# Information projection at one active bound

The half-space is determined by a normal vector v. Its information
normal w solves J w = v. The variational inequality identifies the
projection even if the score comes from a perturbed quadratic model.

## Deviations

The identification theorem requires positive curvature and a nonzero
normal. Its Lipschitz estimate is in the ambient norm and need not be
sharp. No probability or likelihood assumptions enter here.
-/

@[expose] public section

open Set RealInnerProductSpace

namespace Asymptotics.Face

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]

/-- Correct an infeasible unconstrained fit along the information normal. -/
noncomputable def project (v w b : E) : E :=
  b + (max 0 (-⟪v, b⟫) / ⟪v, w⟫) • w

@[simp] theorem project_zero (v w : E) : project v w 0 = 0 := by
  simp [project]

theorem project_depth {v w : E} (hd : 0 < ⟪v, w⟫) (b : E) :
    ⟪v, project v w b⟫ = max 0 ⟪v, b⟫ := by
  rw [project, inner_add_right, real_inner_smul_right, div_mul_cancel₀ _ hd.ne']
  rcases le_total ⟪v, b⟫ 0 with h | h
  · rw [max_eq_right (neg_nonneg.mpr h), max_eq_left h, add_neg_cancel]
  · rw [max_eq_left (neg_nonpos.mpr h), max_eq_right h, add_zero]

theorem project_lipschitz (v w : E) :
    ∃ C > (0 : ℝ), ∀ b b' : E, ‖project v w b - project v w b'‖ ≤ C * ‖b - b'‖ := by
  refine ⟨1 + ‖v‖ / |⟪v, w⟫| * ‖w‖, by positivity, ?_⟩
  intro b b'
  have h : |max 0 (-⟪v, b⟫) - max 0 (-⟪v, b'⟫)| ≤ ‖v‖ * ‖b - b'‖ := by
    rw [max_comm 0, max_comm 0]
    apply (abs_max_sub_max_le_abs _ _ _).trans
    rw [show -⟪v, b⟫ - -⟪v, b'⟫ = -⟪v, b - b'⟫ by rw [inner_sub_right]; ring, abs_neg]
    exact abs_real_inner_le_norm _ _
  rw [project, project, add_sub_add_comm, ← sub_smul, ← sub_div]
  apply (norm_add_le _ _).trans
  rw [norm_smul, Real.norm_eq_abs, abs_div]
  calc
    _ ≤ ‖b - b'‖ + (‖v‖ * ‖b - b'‖ / |⟪v, w⟫|) * ‖w‖ := by gcongr
    _ = _ := by ring

theorem continuous_project (v w : E) : Continuous (project v w) := by
  unfold project
  fun_prop

/-- At the constrained fit it suffices to test the score inequality in
feasible directions. The score may depend on the fitted point. -/
theorem project_optimal [FiniteDimensional ℝ E] {J : E →L[ℝ] E} (H : Information J)
    {v w x b : E} (hw : J w = v) (hd : 0 < ⟪v, w⟫) (hx : 0 ≤ ⟪v, x⟫)
    (hvi : ∀ y : E, 0 ≤ ⟪v, y⟫ → ⟪J b - J x, y - x⟫ ≤ 0) :
    x = project v w b := by
  let y := project v w b
  obtain ⟨hy, hmin, _⟩ := halfspace_quadratic H (rfl : J b = J b) hw hd
  have hle : criterion J (J b) y ≤ criterion J (J b) x := hmin hx
  have hpos : 0 ≤ ⟪J x - J b, y - x⟫ := by
    rw [← neg_sub, inner_neg_left]
    exact neg_nonneg.mpr (hvi y hy)
  by_contra hne
  have hn : 0 < ‖y - x‖ := norm_pos_iff.mpr (sub_ne_zero.mpr (Ne.symm hne))
  have hq := (mul_pos H.positive (sq_pos_of_pos hn)).trans_le (H.lower (y - x))
  exact (sub_nonpos.mpr hle).not_gt (by
    rw [criterion_sub H]
    exact add_pos_of_pos_of_nonneg (half_pos hq) hpos)

end Asymptotics.Face
end
