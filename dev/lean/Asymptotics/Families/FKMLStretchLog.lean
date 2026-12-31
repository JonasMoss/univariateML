module

public import Asymptotics.Families.FKMLStretchBasic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Controlling the log scale in the mixed FKML comparison

## Deviations
Issue #114. The bounds are local in relative scale.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

theorem stretch_log_bound {m : ℝ} (hm : |m| ≤ 1 / 2) : |log (1 + m)| ≤ 2 * |m| := by
  have h : 1 / 2 ≤ 1 + m := by linarith [(abs_le.mp hm).1]
  have h₁ : 0 < 1 + m := by linarith
  have hh := stretch_log_lower h₁ (show (0 : ℝ) < 1 + 0 by norm_num)
  rw [sub_zero, add_zero, log_one, sub_zero] at hh
  rw [abs_le]
  refine ⟨le_trans ?_ hh, by linarith [log_le_sub_one_of_pos h₁, le_abs_self m, abs_nonneg m]⟩
  rw [le_div_iff₀ h₁]
  linarith [neg_le_abs m, mul_le_mul_of_nonneg_left h (abs_nonneg m)]

theorem stepSS_norm {m : ℝ} (hm : |m| ≤ 1 / 2) (x : ℝ) :
    ‖stepSS m x‖ ≤ 2 * |m| + |x| := by
  refine le_trans ?_ (add_le_add (stretch_log_bound hm) (le_refl |x|))
  simpa [stepSS, norm_smul, norm_slowAxis, show ‖scaleAxisSS‖ = 1 by simp [scaleAxisSS]] using
    norm_add_le (log (1 + m) • scaleAxisSS) (x • slowAxis)

end Asymptotics.FKMLMixed
