module

public import Asymptotics.Families.EdgeLoss
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # The Student loss identifies the thin edge

The Student score decreases for large residuals, but the slope in the
width comparison is strictly increasing. Clearing the two positive
denominators factors the difference into positive terms.

## Deviations

The degrees of freedom and the scale are both strictly positive.
-/

public section

open Real Set Filter
namespace Asymptotics.ThinEdge

theorem student_loss {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) :
    IdentifyingLoss (fun x ↦ (ν + 1) / 2 * log (1 + (x / c)^2 / ν))
      (fun x ↦ (ν + 1) * x / (ν * c^2 + x^2)) := by
  constructor
  · intro x _
    exact mul_nonneg (by positivity) (log_nonneg (le_add_of_nonneg_right (by positivity)))
  · intro x hx
    exact mul_pos (by positivity) (log_pos (lt_add_of_pos_right _ (by positivity)))
  · apply Continuous.continuousOn
    fun_prop (disch := intros; positivity)
  · intro x _
    have h := ((((hasDerivAt_id' x).div_const c).pow 2).div_const ν).const_add 1
    have hpos : 0 < 1 + (x / c)^2 / ν := by positivity
    apply ((h.log hpos.ne').const_mul ((ν + 1) / 2)).congr_deriv
    norm_num [Pi.pow_apply]
    field_simp
  · intro w hw a ha b hb hab
    change 0 < a at ha
    change 0 < b at hb
    dsimp only
    rw [← mul_div_assoc, ← mul_div_assoc, div_lt_div_iff₀ (by positivity) (by positivity)]
    apply sub_pos.mp
    convert mul_pos (mul_pos (show 0 < ν + 1 by positivity) (sub_pos.mpr hab))
      (show 0 < ν * c^2 * (1 + w * (a + b)) + (1 + w * a) * (1 + w * b)
        by positivity) using 1
    ring

theorem student_top {ν c : ℝ} (hv : 0 < ν) (hc : 0 < c) :
    Tendsto (fun x : ℝ ↦ (ν + 1) / 2 * log (1 + (x / c)^2 / ν)) atTop atTop := by
  have h := ((tendsto_pow_atTop (by norm_num : (2 : ℕ) ≠ 0)).comp
    (tendsto_id.atTop_div_const hc)).atTop_div_const hv
  exact (tendsto_log_atTop.comp (tendsto_atTop_add_const_left _ 1 h)).const_mul_atTop
    (by positivity)

theorem student_zero {ν c : ℝ} (_hv : 0 < ν) (_hc : 0 < c) :
    (ν + 1) / 2 * log (1 + (0 / c)^2 / ν) = 0 := by simp

end Asymptotics.ThinEdge
