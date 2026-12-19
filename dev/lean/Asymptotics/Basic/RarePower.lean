module

public import Mathlib.Analysis.SpecialFunctions.Log.Basic

set_option linter.style.header false

/-! # Probability of no exceedances across independent blocks

The probability of an exceedance on one block tends to zero and the
expected number of exceedances tends to a finite value. The logarithm
of the no-exceedance probability can be squeezed between elementary
bounds at the probability of no exceedance on one block and its reciprocal.

## Deviations

This is a scalar limit. It also applies when the block counts remain
bounded or the single-block probabilities vanish exactly.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.BlockPacking

theorem rare_power {p : ℕ → ℝ} {m : ℕ → ℕ} {a : ℝ}
    (hp : Tendsto p atTop (𝓝 0))
    (hm : Tendsto (fun n ↦ (m n : ℝ) * p n) atTop (𝓝 a)) :
    Tendsto (fun n ↦ (1 - p n) ^ m n) atTop (𝓝 (exp (-a))) := by
  have hx : Tendsto (fun n ↦ 1 - p n) atTop (𝓝 1) := by simpa using hp.const_sub 1
  have hpos := hx.eventually (lt_mem_nhds one_pos)
  have hlo := hm.neg.div hx one_ne_zero
  rw [div_one] at hlo
  have hl : Tendsto (fun n ↦ (m n : ℝ) * log (1 - p n)) atTop (𝓝 (-a)) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hlo hm.neg ?_ ?_
    · filter_upwards [hpos] with n hn
      have h := log_le_sub_one_of_pos (inv_pos.mpr hn)
      rw [log_inv] at h
      have h' : -(p n) / (1 - p n) ≤ log (1 - p n) := by
        rw [show -(p n) / (1 - p n) = 1 - (1 - p n)⁻¹ by field_simp; ring]
        linarith
      simpa only [← mul_div_assoc, mul_neg, Pi.div_apply] using
        mul_le_mul_of_nonneg_left h' (Nat.cast_nonneg (m n))
    filter_upwards [hpos] with n hn
    have h := log_le_sub_one_of_pos hn
    rw [sub_right_comm, sub_self, zero_sub] at h
    simpa only [mul_neg] using mul_le_mul_of_nonneg_left h (Nat.cast_nonneg (m n))
  refine hl.rexp.congr' ?_
  filter_upwards [hpos] with n hn
  rw [← log_pow, exp_log (pow_pos hn _)]

end Asymptotics.BlockPacking
end
