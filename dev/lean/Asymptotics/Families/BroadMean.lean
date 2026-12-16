module

public import Asymptotics.Families.BroadBasic
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # The mean spatial score is the boundary density

Integrate the negative density derivative over the open half-line.
The sign of the spatial derivative controls the improper integral
even when the derivative diverges at zero.

## Deviations

The loss is continuous at zero, differentiable on the positive half-line
and nondecreasing there. No differentiability at the endpoint is used.
-/

public section

open MeasureTheory Set Real Filter Topology
namespace Asymptotics.ThinEdge

theorem halfLaw_pos (L : ℝ → ℝ) (c : ℝ) : ∀ᵐ x ∂halfLaw L c, 0 < x :=
  (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)

theorem spatial_mean {φ g L : ℝ → ℝ} {c : ℝ}
    (hc : 0 < c) (he : ∀ x, halfDensity L c x = c * exp (-φ x))
    (h0 : φ 0 = 0) (ht : Tendsto φ atTop atTop) (hcont : Continuous φ)
    (hg : ∀ x, 0 < x → HasDerivAt φ (g x) x) (hn : ∀ x, 0 < x → 0 ≤ g x) :
    (∫ x, g x ∂halfLaw L c) = c := by
  have hd : Continuous (halfDensity L c) := by
    rw [funext he]
    exact continuous_const.mul (continuous_exp.comp hcont.neg)
  have ht' : Tendsto (fun x ↦ -(c * exp (-φ x))) atTop (𝓝 0) := by
    simpa using ((tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp ht)).const_mul c).neg
  rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hd.measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hh := integral_Ioi_of_hasDerivAt_of_nonneg (a := 0)
    (g' := fun x ↦ c * exp (-φ x) * g x)
    (continuous_const.mul (continuous_exp.comp hcont.neg)).neg.continuousWithinAt
    (fun x hx ↦ by
      apply (((hg x hx).neg.exp.const_mul c).neg).congr_deriv
      simp only [Pi.neg_apply]
      ring)
    (fun x hx ↦ mul_nonneg (by positivity) (hn x hx)) ht'
  simpa only [he, ENNReal.toReal_ofReal (mul_pos hc (exp_pos _)).le, smul_eq_mul,
    Pi.neg_apply, Pi.mul_apply, Function.comp_apply, h0, neg_zero, exp_zero, mul_one,
    zero_sub, neg_neg] using hh

end Asymptotics.ThinEdge
