module

public import Asymptotics.Families.BroadScale
public import Asymptotics.Families.BroadPowerEnvelope
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

/-! # Log-scale information for the broad power loss

At fixed exponent the scale dependence factors out of the power.
The first moment of that power is the reciprocal exponent, so the
expected negative second log-scale derivative equals the exponent.
The second moment gives the same value for the variance of the score.

## Deviations

Only scale varies here. The derivatives concern positive observations
and scale relative to the true scale.
-/

@[expose] public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

noncomputable def powScore (v x r : ℝ) := v * x ^ v * exp (-v * r) - 1

noncomputable def powCurv (v x r : ℝ) := v ^ 2 * x ^ v * exp (-v * r)

private theorem power_moment {v k : ℝ} (hv : 0 < v) (hk : -1 < k) :
    (∫ x : ℝ, x ^ k ∂halfLaw (power (powerScale v) v) (powerScale v)) =
      powerScale v * (1 / v * Gamma ((k + 1) / v)) := by
  have hc := powerScale_pos hv
  have hm : Measurable (halfDensity (power (powerScale v) v) (powerScale v)) := by
    rw [funext (power_density hc v)]
    fun_prop
  rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [power_density hc v, ENNReal.toReal_ofReal (by positivity :
    0 ≤ powerScale v * exp (-( _ ^ v))), smul_eq_mul]
  simp_rw [show ∀ x : ℝ, powerScale v * exp (-(x ^ v)) * x ^ k =
    powerScale v * (x ^ k * exp (-(x ^ v))) from fun x ↦ by ring]
  rw [integral_const_mul, integral_rpow_mul_exp_neg_rpow hv hk]

private theorem power_first {v : ℝ} (hv : 0 < v) :
    (∫ x : ℝ, x ^ v ∂halfLaw (power (powerScale v) v) (powerScale v)) = 1 / v := by
  rw [power_moment hv (by linarith : -1 < v),
    show (v + 1) / v = 1 + 1 / v by rw [add_div, div_self hv.ne'], powerScale,
    mul_left_comm, inv_mul_cancel₀ (Gamma_pos_of_pos (by positivity)).ne', mul_one]

theorem power_scale {v : ℝ} (hv : 0 < v) :
    ScaleLoss (halfLaw (power (powerScale v) v) (powerScale v))
      (powPhi v) (powScore v) (powCurv v) v where
  score := by
    intro x hx r
    have he : scaleLog (powPhi v) x = fun t ↦ -t - x ^ v * exp (-v * t) := by
      ext t
      rw [scaleLog, powPhi, div_rpow hx.le (exp_pos t).le, ← exp_mul, div_eq_mul_inv,
        ← exp_neg, neg_mul, mul_comm v]
    rw [he]
    have h := ((hasDerivAt_id' r).const_mul (-v)).exp.const_mul (x ^ v)
    apply ((hasDerivAt_id' r).neg.sub h).congr_deriv
    simp only [powScore]
    ring
  curvature := by
    intro x _ r
    have h := ((hasDerivAt_id' r).const_mul (-v)).exp.const_mul (v * x ^ v)
    apply (h.sub_const 1).congr_deriv
    unfold powCurv
    ring
  cont := by intro x; unfold powCurv; fun_prop
  meas := by intro r; unfold powCurv; fun_prop
  bound := by
    have hi := power_moment_integrable hv (by linarith : -1 < v)
    refine ⟨fun x ↦ v ^ 2 * |x ^ v| * exp v, (hi.abs.const_mul _).mul_const _, ?_⟩
    intro x r hr
    rw [powCurv, abs_mul, abs_mul, abs_of_nonneg (sq_nonneg _), abs_of_pos (exp_pos _)]
    apply mul_le_mul_of_nonneg_left _ (by positivity)
    exact exp_le_exp.mpr (by nlinarith [(abs_le.mp hr).1])
  info := by
    simp only [powCurv, mul_zero, exp_zero, mul_one]
    rw [integral_const_mul, power_first hv]
    field_simp
  pos := hv

theorem power_score_moments {v : ℝ} (hv : 0 < v) :
    let μ := halfLaw (power (powerScale v) v) (powerScale v)
    let f := fun x ↦ powScore v x 0
    Measurable f ∧ (∫ x, f x ∂μ) = 0 ∧ (∫ x, f x ^ 2 ∂μ) = v := by
  intro μ f
  let _ : IsProbabilityMeasure μ := power_probability hv
  have hi : Integrable (fun x : ℝ ↦ x ^ v) μ := power_moment_integrable hv (by linarith)
  have h2 : Integrable (fun x : ℝ ↦ x ^ (v + v)) μ := power_moment_integrable hv (by linarith)
  have he (x : ℝ) : f x = v * x ^ v - 1 := by simp [f, powScore]
  refine ⟨by unfold f powScore; fun_prop, ?_, ?_⟩
  · simp_rw [he]
    rw [integral_sub (hi.const_mul v) (integrable_const 1), integral_const_mul,
      power_first hv, integral_const]
    simp [hv.ne']
  · have hs : ∀ᵐ x ∂μ, f x ^ 2 = v ^ 2 * x ^ (v + v) - 2 * v * x ^ v + 1 := by
      have hp : ∀ᵐ x ∂μ, 0 < x :=
        (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
      filter_upwards [hp] with x hx
      rw [he, rpow_add hx]
      ring
    rw [integral_congr_ae hs,
      integral_add (f := fun x ↦ v ^ 2 * x ^ (v + v) - 2 * v * x ^ v)
        ((h2.const_mul (v ^ 2)).sub (hi.const_mul (2 * v))) (integrable_const 1),
      integral_sub (h2.const_mul (v ^ 2)) (hi.const_mul (2 * v)), integral_const_mul,
      integral_const_mul, integral_const, power_first hv,
      power_moment hv (by linarith : -1 < v + v),
      show (v + v + 1) / v = 1 + 1 / v + 1 by field_simp; ring,
      Gamma_add_one (by positivity : 1 + 1 / v ≠ 0), powerScale]
    simp only [probReal_univ, one_smul]
    field_simp [(Gamma_pos_of_pos (by positivity : 0 < 1 + 1 / v)).ne']
    ring

end Asymptotics.ThinEdge
end
