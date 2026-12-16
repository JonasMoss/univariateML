module

public import Asymptotics.Basic.LogWindow
public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Tactic.GCongr
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-!
# Comparing the logarithmic localization radius to endpoint powers

On the interval trimmed at n^(-a), both endpoint logarithms are bounded
in magnitude by a log n. A power gap of 1/2 − ab absorbs the resulting
logarithmic factors uniformly on this interval.

## Deviations

The comparison requires a strict gap, ab < 1/2.
-/

public section

open Real Filter Set Topology

namespace Asymptotics

theorem logWindow_power {a b : ℝ} (ha : 1 < a) (hb : 0 < b) (hab : a * b < 1 / 2)
    (C : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ u ∈ Ioo (0 : ℝ) 1, (n : ℝ) ^ (-a) ≤ min u (1 - u) →
      C * logWindow n * (1 + (|Real.log u| + |Real.log (1 - u)|) ^ 2) <
        (min u (1 - u)) ^ b := by
  let K := |C| * (1 + (2 * a) ^ 2)
  have hr := ((isLittleO_log_rpow_rpow_atTop 3 (sub_pos.mpr hab)).tendsto_div_nhds_zero.comp
    tendsto_natCast_atTop_atTop).const_mul K
  rw [mul_zero] at hr
  filter_upwards [hr.eventually (gt_mem_nhds zero_lt_one),
    tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (0 : ℝ)),
    (tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).eventually
      (eventually_ge_atTop (1 : ℝ))] with n hK hn hl
  intro u hu hmin
  change 0 < (n : ℝ) at hn
  change 1 ≤ log (n : ℝ) at hl
  have hl' := zero_le_one.trans hl
  have ha' := zero_lt_one.trans ha
  have hlog (x : ℝ) (hx : x ≤ 1) (h : (n : ℝ) ^ (-a) ≤ x) :
      |log x| ≤ a * log (n : ℝ) := by
    have hpos := rpow_pos_of_pos hn (-a)
    have hle := Real.log_le_log hpos h
    rw [Real.log_rpow hn] at hle
    rw [abs_of_nonpos (Real.log_nonpos (hpos.le.trans h) hx)]
    linarith only [hle]
  have hs : |log u| + |log (1 - u)| ≤ 2 * a * log (n : ℝ) := by
    linarith only [hlog u hu.2.le (hmin.trans (min_le_left _ _)),
      hlog (1 - u) (sub_le_self _ hu.1.le) (hmin.trans (min_le_right _ _))]
  have hw : logWindow n ≤ log (n : ℝ) / √(n : ℝ) := by
    rw [logWindow, Real.sqrt_div hl']
    exact div_le_div_of_nonneg_right (Real.sqrt_le_self_iff.mpr (.inr hl)) (sqrt_nonneg _)
  have hgap : K * log (n : ℝ) ^ 3 < (n : ℝ) ^ (1 / 2 - a * b) := by
    change K * (log (n : ℝ) ^ (3 : ℝ) / (n : ℝ) ^ (1 / 2 - a * b)) < 1 at hK
    rw [Real.rpow_ofNat, ← mul_div_assoc, div_lt_iff₀ (by positivity), one_mul] at hK
    exact hK
  have hw' : 0 ≤ logWindow n := Real.sqrt_nonneg _
  calc
    _ ≤ |C| * (log (n : ℝ) / √(n : ℝ)) *
        (log (n : ℝ) ^ 2 + (2 * a * log (n : ℝ)) ^ 2) := by
      have hC := le_abs_self C
      have h1 : 1 ≤ log (n : ℝ) ^ 2 := one_le_pow₀ hl
      gcongr
    _ = K * log (n : ℝ) ^ 3 / √(n : ℝ) := by unfold K; ring
    _ < (n : ℝ) ^ (1 / 2 - a * b) / √(n : ℝ) :=
      div_lt_div_of_pos_right hgap (Real.sqrt_pos.mpr hn)
    _ = ((n : ℝ) ^ (-a)) ^ b := by
      rw [Real.sqrt_eq_rpow, ← Real.rpow_sub hn, ← Real.rpow_mul hn.le]
      congr 1
      ring
    _ ≤ _ := Real.rpow_le_rpow (by positivity) hmin hb.le

end Asymptotics

end
