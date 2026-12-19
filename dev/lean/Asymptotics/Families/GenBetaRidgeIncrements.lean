module

public import Asymptotics.Families.GenBetaRidgeBasic
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # Increments of the shape score on log power intervals

The derivative with respect to log power is bounded by an exponentially
decaying function of the scaled observation. The kernel at half power
dominates that function. This retains the power dependence of its
moments after taking increments.

## Deviations

The observation and both powers are positive. The normalized comparison
uses log power intervals of length at most one.
-/

public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

variable {a b y : ℝ}

private def slope (x : ℝ) := x * exp (-x) / (1 - exp (-x))

private theorem positive_gap {x : ℝ} (hx : 0 < x) : 0 < 1 - exp (-x) :=
  sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos hx))

private theorem slope_bound {x : ℝ} (hx : 0 < x) : |slope x| ≤ exp (-(x/2)) := by
  have h : x ≤ exp (x / 2) - exp (-(x / 2)) := by
    have hs := self_le_sinh_iff.mpr (half_pos hx).le
    rw [sinh_eq] at hs
    linarith
  have he := mul_le_mul_of_nonneg_right h (exp_pos (-x)).le
  rw [sub_mul, ← exp_add, ← exp_add, show x/2 + -x = -(x/2) by ring] at he
  unfold slope
  rw [abs_of_pos (div_pos (mul_pos hx (exp_pos _)) (positive_gap hx)),
    div_le_iff₀ (positive_gap hx), mul_sub, mul_one, ← exp_add]
  exact he

private theorem kernel_abs_lower {x : ℝ} (hx : 0 < x) : exp (-x) ≤ |kernel x| := by
  apply le_trans _ (neg_le_abs _)
  unfold kernel
  linarith only [log_le_sub_one_of_pos (positive_gap hx)]

private theorem kernel_mono (ha : 0 < a) (hab : a ≤ b) : kernel a ≤ kernel b :=
  log_le_log (positive_gap ha) (sub_le_sub le_rfl (exp_le_exp.mpr (neg_le_neg hab)))

private theorem log_power_deriv (hy : 0 < y) (t : ℝ) :
    HasDerivAt (fun s ↦ kernel (exp s * y)) (slope (exp t * y)) t := by
  have hd := (hasDerivAt_exp t).mul_const y
  convert (hd.neg.exp.const_sub 1).log (positive_gap (mul_pos (exp_pos t) hy)).ne' using 1
  · rfl
  simp only [Pi.neg_apply]
  unfold slope
  ring

theorem kernel_increment (ha : 0 < a) (hab : a ≤ b) (hy : 0 < y) :
    0 ≤ kernel (b*y) - kernel (a*y) ∧
    kernel (b*y) - kernel (a*y) ≤ (log b - log a) * |kernel (a*y/2)| := by
  have hm := kernel_mono (mul_pos ha hy) (mul_le_mul_of_nonneg_right hab hy.le)
  refine ⟨sub_nonneg.mpr hm, ?_⟩
  have hl := log_le_log ha hab
  have hb (t : ℝ) (ht : t ∈ Icc (log a) (log b)) :
      ‖slope (exp t * y)‖ ≤ |kernel (a*y/2)| := by
    have hs : a ≤ exp t := (log_le_iff_le_exp ha).mp ht.1
    rw [Real.norm_eq_abs]
    refine (slope_bound (mul_pos (exp_pos t) hy)).trans ?_
    refine le_trans ?_ (kernel_abs_lower (half_pos (mul_pos ha hy)))
    apply exp_le_exp.mpr
    gcongr
  have h := (convex_Icc (log a) (log b)).norm_image_sub_le_of_norm_hasDerivWithin_le
    (fun t _ ↦ (log_power_deriv hy t).hasDerivWithinAt) hb
    (left_mem_Icc.mpr hl) (right_mem_Icc.mpr hl)
  rw [Real.norm_eq_abs, Real.norm_eq_abs, exp_log ha, exp_log (ha.trans_le hab),
    abs_of_nonneg (sub_nonneg.mpr hm), abs_of_nonneg (sub_nonneg.mpr hl),
    mul_comm _ (log b - log a)] at h
  exact h

private theorem sqrt_shift (ha : 0 < a) (hab : a ≤ b) (h : log b - log a ≤ 1) :
    √b ≤ 2 * √a ∧ √b - √a ≤ √a * (log b - log a) := by
  have hb := ha.trans_le hab
  have hl := log_le_sub_one_of_pos (div_pos (sqrt_pos.mpr ha) (sqrt_pos.mpr hb))
  rw [log_div (sqrt_pos.mpr ha).ne' (sqrt_pos.mpr hb).ne',
    log_sqrt ha.le, log_sqrt hb.le, le_sub_iff_add_le, le_div_iff₀ (sqrt_pos.mpr hb)] at hl
  have he : √b ≤ 2 * √a := by
    linarith only [hl, mul_le_mul_of_nonneg_right h (sqrt_nonneg b)]
  refine ⟨he, ?_⟩
  linarith only [hl, mul_le_mul_of_nonneg_right he (sub_nonneg.mpr (log_le_log ha hab))]

private theorem kernel_abs_half {x : ℝ} (hx : 0 < x) :
    |kernel x| ≤ |kernel (x / 2)| := by
  have hk : kernel x ≤ 0 :=
    log_nonpos (positive_gap hx).le (sub_le_self _ (exp_pos _).le)
  rw [abs_of_nonpos hk]
  exact (neg_le_neg (kernel_mono (half_pos hx) (half_lt_self hx).le)).trans (neg_le_abs _)

theorem normalized_increment (ha : 0 < a) (hab : a ≤ b) (hy : 0 < y)
    (h : log b - log a ≤ 1) :
    |√b * kernel (b*y) - √a * kernel (a*y)| ≤
      3 * √a * (log b - log a) * |kernel (a*y/2)| := by
  obtain ⟨h₁, h₂⟩ := kernel_increment ha hab hy
  obtain ⟨hs, hd⟩ := sqrt_shift ha hab h
  rw [show √b * kernel (b*y) - √a * kernel (a*y) =
    √b * (kernel (b*y) - kernel (a*y)) + (√b - √a) * kernel (a*y) by ring]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul, abs_mul, abs_of_nonneg (sqrt_nonneg _), abs_of_nonneg h₁,
    abs_of_nonneg (sub_nonneg.mpr (sqrt_le_sqrt hab))]
  have hL := mul_le_mul hs h₂ h₁ (show 0 ≤ 2 * √a by positivity)
  have hR := mul_le_mul hd (kernel_abs_half (mul_pos ha hy)) (abs_nonneg _)
    (mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr (log_le_log ha hab)))
  exact (add_le_add hL hR).trans_eq (by ring)

end
end Asymptotics.GenBetaRidge
end
