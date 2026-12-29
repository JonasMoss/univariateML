module

public import Asymptotics.Families.FKMLContactTripleCore
import all Asymptotics.Edge.CriticalExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Physical and logarithmic scale in the contact expansion, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

def correction (v : V) := log (1+v 0) - v 0

variable {v : V}

theorem correction_bound (hv : ‖v‖ ≤ 1/4) :
    |correction v + v 0 ^ 2/2| ≤ 2 * ‖v‖ * ‖v‖^2 ∧ |correction v| ≤ ‖v‖^2 := by
  have h : |v 0| ≤ ‖v‖ := PiLp.norm_apply_le v 0
  have hs : v 0 ^ 2 ≤ ‖v‖ ^ 2 := sq_le_sq.mpr (h.trans (le_abs_self _))
  have hl := Edge.Gaussian.cubic h (by linarith)
  unfold correction
  exact ⟨hl.trans (mul_le_mul_of_nonneg_left hs (by positivity)),
    abs_le.mpr (by constructor <;> nlinarith [(abs_le.mp hl).1,(abs_le.mp hl).2,
      mul_le_mul_of_nonneg_right hv (sq_nonneg (v 0))])⟩

theorem step_bounds (hv : ‖v‖ ≤ 1/4) :
    ‖step v - axis v‖ ≤ ‖v‖^2 ∧ ‖axis v‖ ≤ 2*‖v‖ ∧ ‖step v‖ ≤ 3*‖v‖ := by
  have ha : ‖axis v‖ ≤ 2*‖v‖ := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow,EuclideanSpace.real_norm_sq_eq,EuclideanSpace.real_norm_sq_eq]
    simp [axis,Fin.sum_univ_succ]
    nlinarith [sq_nonneg (v 0),sq_nonneg (v 1)]
  have hb : ‖step v-axis v‖ ≤ ‖v‖^2 := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [EuclideanSpace.real_norm_sq_eq]
    simpa [step,axis,correction,Fin.sum_univ_succ] using
      (sq_le_sq.mpr ((correction_bound hv).2.trans (le_abs_self _)))
  refine ⟨hb,ha,(norm_le_norm_sub_add _ (axis v)).trans ?_⟩
  nlinarith [norm_nonneg v]

theorem step_inner (t p : ℝ) (z : V) :
    ⟪scoreVector 1 t p,step z⟫ = ⟪pairScore t p,z⟫ + correction z * scaleScore 1 t p := by
  simp [vector_inner,fullScore,projection,step,pair_inner,anchoredScore,correction]
  ring

theorem curvature_step (J : Curvature) (hv : ‖v‖ ≤ 1/4) :
    |⟪J (step v),step v⟫ - ⟪J (axis v),axis v⟫| ≤ (5*‖J‖*‖v‖)*‖v‖^2 := by
  obtain ⟨hd,ha,hs⟩ := step_bounds hv
  rw [show ⟪J (step v),step v⟫ - ⟪J (axis v),axis v⟫ =
    ⟪J (step v-axis v),step v⟫ + ⟪J (axis v),step v-axis v⟫ by
      rw [map_sub,inner_sub_left,inner_sub_right];ring]
  have H (x y : ScoreSpace) : |⟪J x,y⟫| ≤ ‖J‖ * ‖x‖ * ‖y‖ :=
    (abs_real_inner_le_norm _ _).trans (mul_le_mul_of_nonneg_right (J.le_opNorm _) (norm_nonneg _))
  apply (abs_add_le _ _).trans
  apply (add_le_add ((H _ _).trans (mul_le_mul
    (mul_le_mul_of_nonneg_left hd (norm_nonneg J)) hs (by positivity) (by positivity)))
    ((H _ _).trans (mul_le_mul (mul_le_mul_of_nonneg_left ha (norm_nonneg J)) hd
      (by positivity) (by positivity)))).trans
  exact le_of_eq (by ring)

end Asymptotics.FKMLContact.Triple
