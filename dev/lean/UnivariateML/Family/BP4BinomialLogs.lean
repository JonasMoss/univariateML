module

public import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Kernel-checked log enclosures for the two interior binomial peaks

Each logarithm is centered at a nearby power of two. Keeping the
contribution of log 2 symbolic until terms are collected avoids
magnifying its uncertainty in the two large entropy terms.
-/

@[expose] public section

namespace UnivariateML.BP4

open Real Finset

private theorem enclosure {a t l u : ℝ} (k n : ℕ) (ht : |t| < 1)
    (ha : a = 2 ^ k * ((1 + t) / (1 - t)))
    (hl : l / 2 ≤ (∑ i ∈ range n, t ^ (2 * i + 1) / (2 * i + 1)) -
      |t| ^ (2 * n + 1) / (1 - t ^ 2))
    (hu : (∑ i ∈ range n, t ^ (2 * i + 1) / (2 * i + 1)) +
      |t| ^ (2 * n + 1) / (1 - t ^ 2) ≤ u / 2) :
    l ≤ log a - k * log 2 ∧ log a - k * log 2 ≤ u := by
  have hp : 0 < 1 + t := by linarith [(abs_lt.mp ht).1]
  have hm : 0 < 1 - t := by linarith [(abs_lt.mp ht).2]
  rw [ha, log_mul (by positivity) (by positivity), log_pow, add_sub_cancel_left]
  have hb := abs_le.mp (sum_range_sub_log_div_le ht n)
  constructor <;> linarith only [hl, hu, hb.1, hb.2]

private theorem log_3 :
    -0.287682072453 ≤ log 3 - 2 * log 2 ∧
    log 3 - 2 * log 2 ≤ -0.287682072451 := by
  apply enclosure (t := -1 / 7) 2 8 <;> norm_num [sum_range_succ]

private theorem log_5 :
    0.223143551313 ≤ log 5 - 2 * log 2 ∧
    log 5 - 2 * log 2 ≤ 0.223143551315 := by
  apply enclosure (t := 1 / 9) 2 7 <;> norm_num [sum_range_succ]

private theorem log_2000 :
    -0.023716526618 ≤ log 2000 - 11 * log 2 ∧
    log 2000 - 11 * log 2 ≤ -0.023716526616 := by
  apply enclosure (t := -3 / 253) 11 3 <;> norm_num [sum_range_succ]

private theorem log_2001 :
    -0.023216651577 ≤ log 2001 - 11 * log 2 ∧
    log 2001 - 11 * log 2 ≤ -0.023216651575 := by
  apply enclosure (t := -47 / 4049) 11 3 <;> norm_num [sum_range_succ]

private theorem log_2002 :
    -0.022717026285 ≤ log 2002 - 11 * log 2 ∧
    log 2002 - 11 * log 2 ≤ -0.022717026283 := by
  apply enclosure (t := -23 / 2025) 11 3 <;> norm_num [sum_range_succ]

private theorem log_2003 :
    -0.022217650495 ≤ log 2003 - 11 * log 2 ∧
    log 2003 - 11 * log 2 ≤ -0.022217650493 := by
  apply enclosure (t := -45 / 4051) 11 3 <;> norm_num [sum_range_succ]

private theorem log_2004 :
    -0.021718523956 ≤ log 2004 - 11 * log 2 ∧
    log 2004 - 11 * log 2 ≤ -0.021718523954 := by
  apply enclosure (t := -11 / 1013) 11 3 <;> norm_num [sum_range_succ]

private theorem log_5766 :
    -0.306494636028 ≤ log (5766 / 3917) - 1 * log 2 ∧
    log (5766 / 3917) - 1 * log 2 ≤ -0.306494636026 := by
  rw [← Nat.cast_one (R := ℝ)]
  apply enclosure (t := -517 / 3400) 1 8 <;> norm_num [sum_range_succ]

private theorem log_9683 :
    0.211898535385 ≤ log (9683 / 3917) - 1 * log 2 ∧
    log (9683 / 3917) - 1 * log 2 ≤ 0.211898535387 := by
  rw [← Nat.cast_one (R := ℝ)]
  apply enclosure (t := 1849 / 17517) 1 7 <;> norm_num [sum_range_succ]

private theorem log_13600 :
    -0.141550623063 ≤ log (13600 / 3917) - 2 * log 2 ∧
    log (13600 / 3917) - 2 * log 2 ≤ -0.141550623061 := by
  apply enclosure (t := -517 / 7317) 2 6 <;> norm_num [sum_range_succ]

private theorem log_17517 :
    0.111551422165 ≤ log (17517 / 3917) - 2 * log 2 ∧
    log (17517 / 3917) - 2 * log 2 ≤ 0.111551422167 := by
  apply enclosure (t := 1849 / 33185) 2 5 <;> norm_num [sum_range_succ]

private theorem log_21434 :
    0.313358030486 ≤ log (21434 / 3917) - 2 * log 2 ∧
    log (21434 / 3917) - 2 * log 2 ≤ 0.313358030488 := by
  apply enclosure (t := 2883 / 18551) 2 8 <;> norm_num [sum_range_succ]

private theorem log_4 : log 4 = 2 * log 2 := by
  simpa only [show (2 : ℝ) ^ 2 = 4 by norm_num, Nat.cast_ofNat] using log_pow (2 : ℝ) 2

/-- The expanded difference for the histogram with mean 7828234 / 3917. -/
noncomputable def step (z : ℝ) : ℝ :=
  3766 * (log (z + 1) - log (z + 1 - 1999)) +
    150 * (log (z + 1) - log (z + 1 - 2000)) +
    3917 * ((z + 1 - 7828234 / 3917) * log (z + 1 - 7828234 / 3917) -
      (z - 7828234 / 3917) * log (z - 7828234 / 3917) -
      ((z + 1) * log (z + 1) - z * log z))

theorem step_2000 : 0.10 < step 2000 := by
  norm_num [step]
  linarith only [log_2000, log_2001, log_5766, log_9683, log_two_gt_d9, log_two_lt_d9]

theorem step_2001 : -0.013 < step 2001 ∧ step 2001 < -0.012 := by
  norm_num [step]
  constructor <;> linarith only [log_2001, log_2002, log_9683, log_13600,
    log_3, log_two_gt_d9, log_two_lt_d9]

theorem step_2002 : 0.048 < step 2002 := by
  norm_num [step]
  linarith only [log_2002, log_2003, log_13600, log_17517, log_3, log_4,
    log_two_gt_d9, log_two_lt_d9]

theorem step_2003 : step 2003 < -0.12 := by
  norm_num [step]
  linarith only [log_2003, log_2004, log_17517, log_21434, log_4, log_5,
    log_two_gt_d9, log_two_lt_d9]

end UnivariateML.BP4
