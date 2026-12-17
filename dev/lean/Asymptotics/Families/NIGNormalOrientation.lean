module

public import Asymptotics.Families.NIGNormalScaled
public import Asymptotics.Families.NIGNormalDecisionLaw
import all Asymptotics.Families.NIGNormalDecisionLaw
import Mathlib.Tactic

set_option linter.style.header false

/-! # Transferring the normal-limit branch and orientation

The cubic score fixes the sign of the skew coordinate on the free
face. With location held, zero fourth coordinate forces skew to zero.
The two scores used for classification almost surely avoid zero.

## Deviations

The transfer assumes the finite-versus-face sign decision and closeness
of the scaled chart coordinates to the quadratic fit.
-/

@[expose] public section
open Real Set MeasureTheory
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision NIGBoundaryHeldChart

theorem orient (m : Mask) {v z : V} {n : ℕ} (hn : 0 < n) {a : ℝ} (ha : 0 < a)
    (hc : a ≤ |z 2|) (h : ‖scaled m n v - fit m z‖ < a / 2)
    (hv : 0 ≤ v 3) (hd : 0 < v 3 ↔ 0 < inward m z) :
    component (chart m ((√(n:ℝ))⁻¹ • v)) = winner m z := by
  have hs : 0 < √(n:ℝ) := by positivity
  simp only [winner_eq,component,chart_shape,PiLp.smul_apply,smul_eq_mul,
    mul_pos_iff_of_pos_left (inv_pos.mpr hs),hd]
  by_cases hi : 0 < inward m z
  · simp only [ite_eq_left hi]
  have hv0 := le_antisymm (not_lt.mp (mt hd.mp hi)) hv
  rw [ite_eq_right hi,ite_eq_right hi]
  cases m with
  | location k => simp [chart,smallRoot,hv0,unrestricted]
  | both k => simp [chart,hv0,unrestricted]
  | free =>
    have he := (PiLp.norm_apply_le _ 2).trans_lt h
    have hf : fit .free z 2 = 2*z 2/3 := by simp [fit,nuisance,direction]
    rw [PiLp.sub_apply,hf,Real.norm_eq_abs,scaled,PiLp.smul_apply,smul_eq_mul] at he
    rcases le_abs.mp hc with hz | hz
    · have hp : 0 < chart .free ((√(n:ℝ))⁻¹ • v) 2 := by
        apply pos_of_mul_pos_right _ hs.le
        linarith only [(abs_lt.mp he).1,hz,ha]
      simp [unrestricted,hp,ha.trans_le hz]
    have hn' : chart .free ((√(n:ℝ))⁻¹ • v) 2 < 0 := by
      apply neg_of_mul_neg_right _ hs.le
      linarith only [(abs_lt.mp he).2,hz,ha]
    have hz' := neg_pos.mp (ha.trans_le hz)
    simp [unrestricted,hn',hn'.not_gt,hz',hz'.not_gt]

theorem margins (m : Mask) : ∀ᵐ z ∂law, min |inward m z| |z 2| ≠ 0 := by
  filter_upwards [(inward_signs m).1,cubic_signs.1] with z hi hc
  exact (lt_min (abs_pos.mpr hi) (abs_pos.mpr hc)).ne'

theorem score_bound (m : Mask) {M : ℝ} (hM : 0 < M) :
    ∃ K > 0, ∀ z : V, ‖z‖ ≤ M → ‖fit m z‖ ≤ K := by
  obtain ⟨K,hK⟩ := (isCompact_closedBall (0:V) M).exists_bound_of_continuousOn
    (continuous_fit m).continuousOn
  exact ⟨max M K,hM.trans_le (le_max_left _ _),fun z hz ↦
    (hK z (by simpa using hz)).trans (le_max_right _ _)⟩

end Asymptotics.NIGNormalFit
