module

public import Asymptotics.Families.BroadPower
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

/-! # An integrable envelope for translated power losses

The singular part of the secant is bounded by endpoint powers of the
observation. The smallest exponent is `v / 2 - 1`, so the same argument
covers the concave powers and the convex ones.

## Deviations

The envelope is local to the box of scales, translations and exponents
at a fixed positive shape.
-/

@[expose] public section

open Real Set MeasureTheory
namespace Asymptotics.ThinEdge

variable {v : ℝ}

theorem power_moment_integrable (hv : 0 < v) {k : ℝ} (hk : -1 < k) :
    Integrable (fun x : ℝ ↦ x ^ k) (halfLaw (power (powerScale v) v) (powerScale v)) := by
  have hc := powerScale_pos hv
  have hm : Measurable (halfDensity (power (powerScale v) v) (powerScale v)) := by
    simp_rw [funext (power_density hc v)]
    fun_prop
  rw [halfLaw,integrable_withDensity_iff_integrable_smul' hm.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hi : IntegrableOn (fun x : ℝ ↦ x ^ k * exp (-(x ^ v))) (Ioi 0) := by
    apply Integrable.of_integral_ne_zero
    rw [integral_rpow_mul_exp_neg_rpow hv hk]
    exact (mul_pos (one_div_pos.mpr hv) (Gamma_pos_of_pos (div_pos (by linarith) hv))).ne'
  apply (hi.const_mul (powerScale v)).congr
  filter_upwards with x
  simp only [power_density hc v, ENNReal.toReal_ofReal (by positivity :
    0 ≤ powerScale v * exp (-(x ^ v))), smul_eq_mul]
  ring

private theorem first_term {x b u : ℝ} (hx : 0 < x) (hb : 1 / 2 ≤ b)
    (hu : 0 < u) (hu' : u ∈ Icc (v / 2) (2 * v)) :
    (x / b) ^ (u - 1) / b ≤
      (2 : ℝ) ^ (2 * v) * (x ^ (v / 2 - 1) + x ^ (2 * v - 1)) := by
  have hb' : 0 < b := by linarith
  have hz : x / b ≤ 2 * x := (div_le_iff₀ hb').mpr (by nlinarith)
  have hpow : x ^ (u - 1) ≤ x ^ (v / 2 - 1) + x ^ (2 * v - 1) := by
    rcases le_total x 1 with h|h
    · exact (rpow_le_rpow_of_exponent_ge hx h (sub_le_sub hu'.1 (le_refl 1))).trans
        (le_add_of_nonneg_right (by positivity))
    · exact (rpow_le_rpow_of_exponent_le h (sub_le_sub hu'.2 (le_refl 1))).trans
        (le_add_of_nonneg_left (by positivity))
  calc
    _ = (x / b) ^ u / x := by rw [rpow_sub_one (by positivity)]; field_simp
    _ ≤ (2 * x) ^ u / x :=
      div_le_div_of_nonneg_right (rpow_le_rpow (by positivity) hz hu.le) hx.le
    _ = (2 : ℝ) ^ u * x ^ (u - 1) := by rw [mul_rpow (by norm_num) hx.le,
      rpow_sub_one hx.ne', mul_div_assoc]
    _ ≤ _ := mul_le_mul (rpow_le_rpow_of_exponent_le (by norm_num) hu'.2) hpow
      (by positivity) (by positivity)

private theorem second_term {x b u : ℝ} (hx : 0 < x) (hb : 1 / 2 ≤ b)
    (hu : 0 < u) (hu' : u ≤ 2 * v) :
    (x / b + 2) ^ u / b ≤ 2 * (4 : ℝ) ^ (2 * v) * (1 + x ^ (2 * v)) := by
  have hb' : 0 < b := by linarith
  have hz : x / b ≤ 2 * x := (div_le_iff₀ hb').mpr (by nlinarith)
  have hh : 1 ≤ 4 * max x 1 := by linarith [le_max_right x 1]
  have hh' : x / b + 2 ≤ 4 * max x 1 := by linarith [le_max_left x 1,le_max_right x 1]
  have hpow : (max x 1) ^ (2 * v) ≤ 1 + x ^ (2 * v) := by
    rcases max_choice x 1 with h|h
    · rw [h]; exact le_add_of_nonneg_left zero_le_one
    · rw [h,one_rpow]; exact le_add_of_nonneg_right (by positivity)
  calc
    _ ≤ (4 * max x 1) ^ (2 * v) / (1 / 2) := by
      apply (div_le_div_of_nonneg_right ((rpow_le_rpow (by positivity) hh' hu.le).trans
        (rpow_le_rpow_of_exponent_le hh hu')) hb'.le).trans
      exact div_le_div_of_nonneg_left (by positivity) (by norm_num) hb
    _ = 2 * (4 : ℝ) ^ (2 * v) * (max x 1) ^ (2 * v) := by
      rw [mul_rpow (by norm_num) (by positivity)]
      ring
    _ ≤ _ := mul_le_mul_of_nonneg_left hpow (by positivity)


theorem power_bound (hv : 0 < v) :
    ∃ H : ℝ → ℝ, Integrable H (halfLaw (power (powerScale v) v) (powerScale v)) ∧
      ∀ x, ∀ p ∈ box v, |quotient powPhi powGrad x p| ≤ H x := by
  let μ := halfLaw (power (powerScale v) v) (powerScale v)
  let _ : IsProbabilityMeasure μ := power_probability hv
  let H (x : ℝ) := (1 + 2 * v) * ((2 : ℝ) ^ (2 * v) *
    (x ^ (v / 2 - 1) + x ^ (2 * v - 1)) + 2 * (4 : ℝ) ^ (2 * v) * (1 + x ^ (2 * v)))
  have hi : Integrable H μ := by
    have h (k : ℝ) (hk : -1 < k) : Integrable (fun x : ℝ ↦ x ^ k) μ :=
      power_moment_integrable hv hk
    exact Integrable.const_mul ((Integrable.const_mul
      ((h (v / 2 - 1) (by linarith)).add (h (2 * v - 1) (by linarith))) _).add
      (Integrable.const_mul ((integrable_const (1 : ℝ)).add (h (2 * v) (by linarith))) _)) _
  refine ⟨fun x ↦ |H x|,hi.abs,?_⟩
  rintro x ⟨d,b,u⟩ ⟨hd,hb,hu⟩
  change d ∈ Icc (-1 : ℝ) 1 at hd
  change b ∈ Icc (1 / 2 : ℝ) 2 at hb
  change u ∈ Icc (v / 2) (2 * v) at hu
  by_cases hx : 0 < x
  · have hb' := lt_of_lt_of_le (by norm_num : (0 : ℝ) < 1 / 2) hb.1
    have hu' := (half_pos hv).trans_le hu.1
    have hd' : |d / b| ≤ 2 := by
      rw [abs_div,abs_of_pos hb',div_le_iff₀ hb']
      linarith [abs_le.mpr hd,hb.1]
    apply le_trans _ (le_abs_self (H x))
    rw [quotient,ite_eq_left hx,abs_div,abs_of_pos hb']
    apply (div_le_div_of_nonneg_right (power_secant (div_pos hx hb') hd' hu') hb'.le).trans
    rw [mul_div_assoc,add_div]
    exact mul_le_mul (by linarith [hu.2] : 1 + u ≤ 1 + 2 * v)
      (add_le_add (first_term hx hb.1 hu' hu) (second_term hx hb.1 hu' hu.2))
      (by positivity) (by positivity)
  · rw [quotient,ite_eq_right hx,abs_zero]
    exact abs_nonneg _

end Asymptotics.ThinEdge
