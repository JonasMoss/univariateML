module

public import Asymptotics.Families.BroadPowerJoint
public import Asymptotics.Families.BroadCenter
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

set_option linter.style.header false

/-! # Centering the power shape score

For exponents near a fixed positive shape, the logarithmic derivative
times the unnormalized density is bounded near zero. Beyond one a single
stretched exponential controls the entire interval of exponents.

## Deviations

The calculation differentiates the unit broad scale density on the positive
half-line. It supplies the first derivative of the log normalizing constant.
-/

public section

open MeasureTheory Set Real

namespace Asymptotics.ThinEdge

variable {v : ℝ}

theorem powShape_deriv (u : ℝ) {x : ℝ} (hx : 0 < x) :
    HasDerivAt (fun w ↦ -powPhi w x) (powShape u x) u := by
  apply ((hasDerivAt_id' u).const_rpow hx).neg.congr_deriv
  unfold powShape
  ring

theorem powShape_envelope (hv : 0 < v) :
    ∃ H : ℝ → ℝ, IntegrableOn H (Ioi 0) ∧ ∀ u ∈ Icc (v / 2) (2 * v),
      ∀ x, 0 < x → |exp (-powPhi u x) * powShape u x| ≤ H x := by
  let C := (Icc (0 : ℝ) 1).indicator (fun _ ↦ 1 / (v / 2))
  have hi : Integrable C volume :=
    (integrable_indicator_iff measurableSet_Icc).mpr continuous_const.integrableOn_Icc
  have ht := integrableOn_rpow_mul_exp_neg_rpow (s := 2 * v + 1) (by linarith)
    (half_pos hv)
  refine ⟨fun x ↦ C x + x ^ (2 * v + 1) * exp (-x ^ (v / 2)), hi.integrableOn.add ht, ?_⟩
  intro u hu x hx
  dsimp only
  have hu0 := (half_pos hv).trans_le hu.1
  rw [powPhi, powShape, abs_mul, abs_of_pos (exp_pos _), abs_neg, mul_comm (exp _)]
  rcases le_or_gt x 1 with h | h
  · apply le_trans _ (le_add_of_nonneg_right (by positivity))
    unfold C
    rw [indicator_of_mem (show x ∈ Icc (0 : ℝ) 1 from ⟨hx.le, h⟩), mul_comm (x ^ u)]
    exact (mul_le_of_le_one_right (abs_nonneg _) (exp_le_one_iff.mpr
      (neg_nonpos.mpr (by positivity)))).trans
        ((abs_log_mul_self_rpow_lt x u hx h hu0).le.trans
          (one_div_le_one_div_of_le (half_pos hv) hu.1))
  · unfold C
    rw [indicator_of_notMem (show x ∉ Icc (0 : ℝ) 1 from fun h' ↦ h.not_ge h'.2), zero_add,
      abs_of_nonneg (mul_nonneg (by positivity) (log_nonneg h.le)), rpow_add hx, rpow_one]
    refine mul_le_mul ?_ ?_ (exp_pos _).le (by positivity)
    · exact mul_le_mul (rpow_le_rpow_of_exponent_le h.le hu.2)
        ((log_le_sub_one_of_pos hx).trans (sub_le_self _ zero_le_one))
        (log_nonneg h.le) (by positivity)
    · exact exp_le_exp.mpr (neg_le_neg (rpow_le_rpow_of_exponent_le h.le hu.1))

theorem power_center (hv : 0 < v) :
    HasDerivAt (fun w ↦ log (powerScale w))
      (-(∫ x, powShape v x ∂halfLaw (power (powerScale v) v) (powerScale v))) v :=
  center_deriv (φ := powPhi) (g := powShape) hv (fun _ ↦ powerScale_pos)
    (power_density (powerScale_pos hv) v) (continuous_id.rpow_const fun _ ↦ Or.inr hv.le)
    (fun _ ↦ power_inv_mass) (fun _ _ ↦ by unfold powPhi; fun_prop) (powShape_measurable v)
    (fun u _ _ ↦ powShape_deriv u) (powShape_envelope hv)

end Asymptotics.ThinEdge

end
