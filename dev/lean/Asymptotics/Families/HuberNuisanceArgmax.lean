module

public import Asymptotics.Families.HuberNormalLAN

set_option linter.style.header false

/-! # Location and scale maximizers of the Huber endpoint quadratics

The update never increases the norm of the score. Moving
away from it costs at least half the squared distance. Every update in
a bounded ball is a feasible trial once the corresponding scale interval
lies inside the positive half-line.

## Deviations

The two information matrices are for standardized truth.
-/

@[expose] public section

open Real RealInnerProductSpace

namespace Asymptotics.HuberFaceScore
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "Mat" => Matrix (Fin 2) (Fin 2) ℝ

def Suitable (J : Mat) : Prop := J = laplaceInfo ∨ J = normalInfo

/-- The location and scale coordinates of the inverse-information update. -/
def step (J : Mat) (z : V) : V := WithLp.toLp 2 ![z 0, z 1 / J 1 1]

theorem step_cont (J : Mat) : Continuous (step J) := by
  unfold step
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> dsimp <;> fun_prop

private theorem norm_sq (v : V) : ‖v‖ ^ 2 = v 0 ^ 2 + v 1 ^ 2 := by
  rw [EuclideanSpace.norm_eq, sq_sqrt (by positivity)]
  simp [Fin.sum_univ_two]

theorem step_bound {J : Mat} (h : Suitable J) (z : V) : ‖step J z‖ ≤ ‖z‖ := by
  apply le_of_sq_le_sq _ (norm_nonneg _)
  rw [norm_sq, norm_sq]
  rcases h with rfl | rfl
  · simp [step, laplaceInfo]
  · simp [step, normalInfo]
    nlinarith [sq_nonneg (z 1)]

private theorem quadratic_eq {J : Mat} (h : Suitable J) (z v : V) :
    quadratic J z v = z 0 * v 0 + z 1 * v 1 - (v 0 ^ 2 + J 1 1 * v 1 ^ 2) / 2 := by
  rw [quadratic, real_inner_comm v (Matrix.toEuclideanCLM (𝕜 := ℝ) J v),
    Matrix.inner_toEuclideanCLM,
    PiLp.inner_apply]
  rcases h with rfl | rfl <;>
    simp [laplaceInfo, normalInfo, Matrix.mulVec, dotProduct, Fin.sum_univ_two] <;> ring

theorem step_gap {J : Mat} (h : Suitable J) (z v : V) :
    ‖v - step J z‖ ^ 2 / 2 ≤ quadratic J z (step J z) - quadratic J z v := by
  rw [norm_sq, quadratic_eq h, quadratic_eq h]
  rcases h with rfl | rfl
  · simp only [Fin.isValue, step, laplaceInfo, Matrix.one_apply_eq, div_one, PiLp.sub_apply,
      Matrix.cons_val_zero, Matrix.cons_val_one, Matrix.cons_val_fin_one, one_mul]
    exact le_of_eq (by ring)
  · simp [step, normalInfo]
    nlinarith only [sq_nonneg (v 1 - z 1 / 2)]

theorem realize {K : ℝ} {n : ℕ} (hn : 0 < n) (hk : K / sqrt n < 1 / 2)
    (v : V) (hv : ‖v‖ ≤ K) :
    ∃ m σ : ℝ, 0 < σ ∧ |m| ≤ K / sqrt n ∧ |σ - 1| ≤ K / sqrt n ∧
      localParam n m σ = v := by
  have hr : 0 < sqrt n := by positivity
  have hb (i : Fin 2) : |v i / sqrt n| ≤ K / sqrt n := by
    rw [abs_div, abs_of_pos hr]
    exact div_le_div_of_nonneg_right ((PiLp.norm_apply_le v i).trans hv) hr.le
  refine ⟨v 0 / sqrt n, 1 + v 1 / sqrt n, ?_, hb 0, ?_, ?_⟩
  · linarith [(abs_lt.mp ((hb 1).trans_lt hk)).1]
  · rw [add_sub_cancel_left]
    exact hb 1
  · ext i
    fin_cases i <;> simp [localParam] <;> field_simp

end
end Asymptotics.HuberFaceScore
end
