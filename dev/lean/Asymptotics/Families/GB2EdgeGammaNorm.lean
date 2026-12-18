module

public import Asymptotics.Families.LeftGB2NormalizerPaths
import UnivariateML.Family.ShapeFacesFellerPareto
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds

set_option linter.style.header false

/-! # Gamma increment at the exponential penalty axis

Convexity sandwiches a log-gamma increment between two digamma values.
The score-gap remainder bound gives both at the required inverse-shape
scale even as the increment tends to zero.

## Deviations

Both the shape and the increment are positive. This is a one-sided
difference quotient, with no derivative assertion for the full likelihood.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
open LeftGB2NormalizerPaths UnivariateML.Gamma

private theorem gap_bounds {z : ℝ} (hz : 0 < z) :
    1 / (2 * z) ≤ scoreGap z ∧ scoreGap z ≤ 1 / (2 * z) + 1 / (12 * z ^ 2) := by
  have th : Tendsto (fun x : ℝ ↦ 1 / (2 * x)) atTop (𝓝 0) := by
    simpa only [one_div,mul_inv_rev,mul_zero,zero_mul] using
      (tendsto_inv_atTop_zero (𝕜 := ℝ)).mul_const (2:ℝ)⁻¹
  have tl := (scoreGap_tendsto_atTop.const_sub (scoreGap z)).sub (th.const_sub (1 / (2 * z)))
  rw [sub_zero,sub_zero] at tl
  have hb := (eventually_ge_atTop z).mono fun _ hx ↦
    UnivariateML.ShapeFacesFellerPareto.digamma_difference_bounds hz hx
  have hlo := ge_of_tendsto tl (hb.mono fun _ h ↦ h.1)
  have hhi : scoreGap z - 1 / (2 * z) ≤ 1 / (12 * z ^ 2) :=
    le_of_tendsto tl (hb.mono fun _ h ↦ h.2.trans (sub_le_self _ (by positivity)))
  constructor <;> linarith

theorem scaled_scoreGap :
    Tendsto (fun z : ℝ ↦ z * scoreGap z) atTop (𝓝 (1 / 2)) := by
  have ht := ((tendsto_inv_atTop_zero (𝕜 := ℝ)).div_const 12).const_add (1 / 2)
  rw [zero_div,add_zero] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    apply le_trans _ (mul_le_mul_of_nonneg_left (gap_bounds hz).1 hz.le)
    exact le_of_eq (by field_simp)
  · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
    apply (mul_le_mul_of_nonneg_left (gap_bounds hz).2 hz.le).trans
    exact le_of_eq (by field_simp)

theorem gamma_increment {p q : ℕ → ℝ} (hp : ∀ n, 0 < p n) (hq : ∀ n, 0 < q n)
    (tp : Tendsto p atTop atTop) (tq : Tendsto q atTop (𝓝 0)) :
    Tendsto (fun n ↦ p n * (increment (q n) (p n) - log (1 + p n))) atTop (𝓝 (-(3 : ℝ) / 2)) := by
  have tb := (tendsto_mul_log_one_add_div_atTop (1:ℝ)).comp tp
  have tlo := (scaled_scoreGap.comp tp).neg.sub tb
  norm_num at tlo
  have ts : Tendsto (fun n ↦ p n + q n) atTop atTop :=
    tendsto_atTop_mono (fun n ↦ le_add_of_nonneg_right (hq n).le) tp
  have tr : Tendsto (fun n ↦ p n / (p n + q n)) atTop (𝓝 1) := by
    have h := (tq.div_atTop ts).const_sub 1
    rw [sub_zero] at h
    apply h.congr fun n ↦ ?_
    have hn := add_pos (hp n) (hq n)
    field_simp
    ring
  have thi := (tq.sub (tr.mul (scaled_scoreGap.comp ts))).sub tb
  norm_num at thi
  have he (n : ℕ) : log (1 + 1 / p n) = log (1 + p n) - log (p n) := by
    have h := hp n
    rw [← log_div (by positivity) h.ne', show 1 + 1 / p n = (1 + p n) / p n by field_simp; ring]
  rw [neg_div]
  simp only [one_div] at he
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tlo thi
  · filter_upwards with n
    simp only [scoreGap, he]
    linarith only [mul_le_mul_of_nonneg_left (increment_bounds (hq n) (hp n)).1 (hp n).le]
  · filter_upwards with n
    have hn := hp n
    have hs := add_pos hn (hq n)
    have hh := log_le_sub_one_of_pos (div_pos hs hn)
    rw [log_div hs.ne' hn.ne', show (p n + q n) / p n - 1 = q n / p n by field_simp; ring] at hh
    simp only [scoreGap, he]
    rw [← mul_assoc, div_mul_cancel₀ _ hs.ne']
    linarith only [(le_div_iff₀ hn).mp hh,
      mul_le_mul_of_nonneg_left (increment_bounds (hq n) hn).2 hn.le]

end Asymptotics.GB2Edge
end
