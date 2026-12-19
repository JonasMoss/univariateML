module

public import Asymptotics.Families.HuberCoreShell
public import Asymptotics.Families.HuberCoreRefit

set_option linter.style.header false

/-! # Scale and location errors in the mean Huber bump

Changing the scale changes the physical width and the coefficient of
the bump. Each effect is bounded by half the scale error times the
width, before dividing by the scale. The probability of the larger
support supplies another width factor. Translation is handled by the
Lipschitz estimate for the Laplace density.

## Deviations

The effective scale is restricted to the interval from one half to two.
-/

public section
open Real Set MeasureTheory
namespace Asymptotics.HuberCore
open LeftHuberLaplaceMoments HuberLaplaceWindow

attribute [local instance] LeftHuberLaplaceMoments.probability

theorem bump_div {b : ℝ} (hb : 0 < b) (h x : ℝ) :
    bump h (x/b) = bump (b*h) x / b := by
  simp only [bump,abs_div,abs_of_pos hb,div_le_iff₀ hb,mul_comm h b]
  split_ifs
  · by_cases hh : h = 0
    · simp [hh]
    field_simp
  simp

private theorem scale_envelope {h b : ℝ} (hh : 0 < h) (hb : 0 < b) (hb' : b ≤ 2) (x : ℝ) :
    |bump (b*h) x - b * bump h x| ≤ band (2*h) (|b-1| * h) x := by
  unfold band
  by_cases hx : |x| ≤ 2*h
  · rw [indicator_of_mem (abs_le.mp hx)]
    have hw := increment (mul_pos hb hh).le hh.le x
    rw [show b*h-h = (b-1)*h by ring,abs_mul,abs_of_pos hh] at hw
    refine (abs_sub_le _ (bump h x) _).trans ?_
    rw [abs_sub_comm (bump h x),show b * bump h x - bump h x = (b-1)*bump h x by ring,
      abs_mul,abs_of_nonneg (bump_nonneg hh x)]
    linarith only [hw,mul_le_mul_of_nonneg_left (bump_le_half hh x) (abs_nonneg (b-1))]
  rw [indicator_of_notMem (fun h ↦ hx (abs_le.mpr h)),bump,ite_eq_right
    (fun e ↦ hx (e.trans (mul_le_mul_of_nonneg_right hb' hh.le))),bump,
    ite_eq_right (fun e ↦ hx (e.trans (by linarith)))]
  simp

theorem mean_scale {h b : ℝ} (hh : 0 < h) (hb : 1 / 2 ≤ b) (hb' : b ≤ 2) (m : ℝ) :
    |(∫ x, bump (b*h) (x-m) ∂law)/b - ∫ x, bump h x ∂law| ≤ 4 * (|m|+|b-1|) * h^2 := by
  have hp : 0 < b := by linarith
  have hm := mean_shift (mul_pos hp hh).le m
  simp only [sub_zero] at hm
  have hs : |(∫ x, bump (b*h) x ∂law) - b * ∫ x, bump h x ∂law| ≤ 2*h*(|b-1| * h) := by
    have hi := (bump_two (mul_pos hp hh).le).integrable (by norm_num)
    have hj := ((bump_two hh.le).integrable (by norm_num)).const_mul b
    rw [← integral_const_mul,← integral_sub hi hj]
    exact abs_integral_le_integral_abs.trans ((integral_mono (hi.sub hj).abs
      (band_integrable _ _) (scale_envelope hh hp hb')).trans (band_bound (by positivity)
      (by positivity)))
  rw [show ∀ x y : ℝ, x/b - y = (x-b*y)/b from fun _ _ ↦ by field_simp,
    abs_div,abs_of_pos hp,div_le_iff₀ hp]
  refine (abs_sub_le _ (∫ x, bump (b*h) x ∂law) _).trans ((add_le_add hm hs).trans ?_)
  have hb2 : b^2 ≤ 4 := by nlinarith
  linarith only [mul_le_mul_of_nonneg_right hb2 (show 0 ≤ |m| * h^2 by positivity),
    mul_le_mul_of_nonneg_left hb (show 0 ≤ 4 * (|m|+|b-1|) * h^2 by positivity)]

end Asymptotics.HuberCore
end
