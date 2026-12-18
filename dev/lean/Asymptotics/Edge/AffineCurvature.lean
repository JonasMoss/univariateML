module

public import Asymptotics.Edge.OneSidedCurvature
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Testing both endpoints of an affine perturbation

A negative pole in the standardized observation direction forces any
integrable direction to vanish at each endpoint with infinite inverse
second moment. Two distinct such endpoints eliminate the affine part.

## Deviations

The interval has endpoints 0 and T. The law need not be symmetric.
Only an integrable upper envelope for the remainder is required.
-/

public section
open MeasureTheory Set
namespace Asymptotics.OneSidedCurvature

private theorem isolate {d y u a k B F : ℝ} (hd : 0 < d) (hy : d ≤ y) (hk : 0 < k)
    (hf : F ≤ B - k * ((a * y + u) / d) ^ 2) :
    F ≤ B + k*a^2 - (k/2)*(u/y)^2 := by
  have hy' := hd.trans_le hy
  have h : ((a*y+u)/y)^2 ≤ ((a*y+u)/d)^2 := by
    rw [div_pow,div_pow]
    exact div_le_div_of_nonneg_left (sq_nonneg _) (by positivity)
      (pow_le_pow_left₀ hd.le hy 2)
  rw [add_div,mul_div_cancel_right₀ _ hy'.ne'] at h
  have h' : (u/y)^2 ≤ 2*((a*y+u)/d)^2 + 2*a^2 := by
    linarith only [h,sq_nonneg (2*a+u/y)]
  linarith only [hf,mul_le_mul_of_nonneg_left h' hk.le]

/-- It suffices to check the mean Hessian on directions with no affine
motion, even when either inverse second moment diverges only logarithmically. -/
theorem affine_stationary_of_integrable {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {F B : ℝ → ℝ} {a m T k : ℝ}
    (hT : 0 < T) (hs : ∀ᵐ x ∂ν, x ∈ Ioo 0 T)
    (hL : ¬ Integrable (fun x ↦ x⁻¹ ^ 2) ν)
    (hR : ¬ Integrable (fun x ↦ (T-x)⁻¹ ^ 2) ν)
    (hB : Integrable B ν) (hk : 0 < k)
    (hf : ∀ᵐ x ∂ν, F x ≤ B x - k * ((a * x + m) / min x (T - x)) ^ 2)
    (hi : Integrable F ν) : a = 0 ∧ m = 0 := by
  have hb := hB.add (integrable_const (k*a^2))
  have hc := half_pos hk
  have hl : m = 0 := by
    by_contra hn
    refine not_integrable_of_pole (y := id) measurable_id hL hb hn hc ?_ hi
    filter_upwards [hs,hf] with x hx h
    exact isolate (lt_min hx.1 (sub_pos.mpr hx.2)) (min_le_left _ _) hk h
  have hr : a*T+m = 0 := by
    by_contra hn
    refine not_integrable_of_pole (y := fun x ↦ T-x) (by fun_prop) hR hb hn hc ?_ hi
    filter_upwards [hs,hf] with x hx h
    rw [show a*x+m = -a*(T-x)+(a*T+m) by ring] at h
    simpa only [neg_sq,Pi.add_apply] using
      isolate (lt_min hx.1 (sub_pos.mpr hx.2)) (min_le_right _ _) hk h
  exact ⟨(mul_eq_zero.mp (show a*T = 0 by linarith)).resolve_right hT.ne',hl⟩

end Asymptotics.OneSidedCurvature
