module

public import Asymptotics.Families.FKMLContactVectorStep
public import Asymptotics.Families.FKMLContactTripleStep
import all Asymptotics.Edge.CriticalExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Physical and logarithmic scale in the contact expansion, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

def locCorrection (v : V) := (1+v 0)/(1+v 1)-1-(v 0-v 1)

def logCorrection (v : V) := log (1+v 0) - v 0

variable {v : V}

theorem logCorrection_bound (hv : ‖v‖ ≤ 1/4) :
    |logCorrection v + v 0 ^ 2/2| ≤ 2 * ‖v‖ * ‖v‖^2 ∧ |logCorrection v| ≤ ‖v‖^2 := by
  have h : |v 0| ≤ ‖v‖ := PiLp.norm_apply_le v 0
  have hs : v 0 ^ 2 ≤ ‖v‖ ^ 2 := sq_le_sq.mpr (h.trans (le_abs_self _))
  have hl := Edge.Gaussian.cubic h (by linarith)
  unfold logCorrection
  exact ⟨hl.trans (mul_le_mul_of_nonneg_left hs (by positivity)),
    abs_le.mpr (by constructor <;> nlinarith [(abs_le.mp hl).1,(abs_le.mp hl).2,
      mul_le_mul_of_nonneg_right hv (sq_nonneg (v 0))])⟩

theorem loc_bound (hv : ‖v‖ ≤ 1/4) :
    |locCorrection v - (v 1^2 - v 0*v 1)| ≤ 4*‖v‖*‖v‖^2 ∧
    |locCorrection v| ≤ 4*‖v‖^2 := by
  have h₀ : |v 0| ≤ ‖v‖ := PiLp.norm_apply_le v 0
  have h₁ : |v 1| ≤ ‖v‖ := PiLp.norm_apply_le v 1
  have h₂ : 1/2 ≤ 1+v 1 := by linarith [(abs_le.mp h₁).1]
  have h₃ : 0 < 1+v 1 := by linarith
  have hx : locCorrection v*(1+v 1) = v 1^2-v 0*v 1 := by
    unfold locCorrection
    field_simp
    ring
  have ha : |locCorrection v| ≤ 4*‖v‖^2 := by
    have hb := abs_sub (v 1^2) (v 0*v 1)
    rw [← hx,abs_mul,abs_of_pos h₃,abs_pow,abs_mul] at hb
    linarith only [hb,mul_le_mul_of_nonneg_left h₂ (abs_nonneg (locCorrection v)),
      mul_le_mul h₀ h₁ (abs_nonneg _) (norm_nonneg _),pow_le_pow_left₀ (abs_nonneg _) h₁ 2]
  refine ⟨?_,ha⟩
  rw [← hx,show locCorrection v-locCorrection v*(1+v 1) = -(v 1*locCorrection v) by ring,
    abs_neg,abs_mul]
  exact (mul_le_mul h₁ ha (abs_nonneg _) (norm_nonneg _)).trans_eq (by ring)

theorem step_bounds (hv : ‖v‖ ≤ 1/4) :
    ‖step v - axis v‖ ≤ 5*‖v‖^2 ∧ ‖axis v‖ ≤ 2*‖v‖ ∧ ‖step v‖ ≤ 4*‖v‖ := by
  have ha : ‖axis v‖ ≤ 2*‖v‖ := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [mul_pow,EuclideanSpace.real_norm_sq_eq,EuclideanSpace.real_norm_sq_eq]
    simp [axis,Fin.sum_univ_succ]
    nlinarith [sq_nonneg (v 0),sq_nonneg (v 1),sq_nonneg (v 2),sq_nonneg (v 0+v 1)]
  have hb : ‖step v-axis v‖ ≤ 5*‖v‖^2 := by
    apply le_of_sq_le_sq _ (by positivity)
    rw [EuclideanSpace.real_norm_sq_eq]
    have h₁ := sq_le_sq.mpr ((logCorrection_bound hv).2.trans (le_abs_self _))
    have h₂ := sq_le_sq.mpr ((loc_bound hv).2.trans (le_abs_self _))
    simp [step,axis,Fin.sum_univ_succ]
    unfold logCorrection at h₁
    unfold locCorrection at h₂
    linarith only [h₁,h₂,sq_nonneg (‖v‖^2)]
  refine ⟨hb,ha,(norm_le_norm_sub_add _ (axis v)).trans ?_⟩
  nlinarith [norm_nonneg v]

theorem step_inner (t p : ℝ) (z : V) :
    ⟪scoreVector 1 t p,step z⟫ = ⟪scores t p,z⟫ + logCorrection z * scaleScore 1 t p +
      locCorrection z * locationScore 1 t p := by
  simp [vector_inner,fullScore,projection,step,scores_inner,anchoredScore,contactScore,logCorrection,locCorrection]
  ring

theorem curvature_step (J : Curvature) (hv : ‖v‖ ≤ 1/4) :
    |⟪J (step v),step v⟫ - ⟪J (axis v),axis v⟫| ≤ (30*‖J‖*‖v‖)*‖v‖^2 := by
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

end Asymptotics.FKMLContact.Vector
