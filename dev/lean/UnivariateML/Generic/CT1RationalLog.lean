module

public import UnivariateML.Generic.W1Bounds
public import Mathlib.Data.Rat.BigOperators

/-! Range reduction for rational logarithm certificates. -/

@[expose] public section

namespace UnivariateML.CT1RationalLog

open Finset Real Set

/-- Lower endpoint of the logarithm-series enclosure, evaluated over rationals. -/
def lower (x : ℚ) (n : ℕ) : ℚ :=
  let t := (x - 1) / (x + 1)
  2 * ∑ i ∈ range n, t ^ (2 * i + 1) / (2 * i + 1)

/-- Upper endpoint with a geometric remainder. -/
def upper (x : ℚ) (n : ℕ) : ℚ :=
  let t := (x - 1) / (x + 1)
  lower x n + 2 * (t ^ (2 * n + 1) / (1 - t ^ 2))

/-- Check a positive rational argument through a power-of-two reduction.
When the reduced argument is in `[1,2]`, the series variable is at most `1/3`. -/
theorem reduced_bounds {x y : ℚ} {k : ℤ} (hy : 1 ≤ y)
    (hx : x = 2 ^ k * y) (n : ℕ) :
    log (x : ℝ) ∈ Icc
      (((k : ℝ) * (if k < 0 then upper 2 n else lower 2 n : ℚ)) + lower y n)
      (((k : ℝ) * (if k < 0 then lower 2 n else upper 2 n : ℚ)) + upper y n) := by
  have cast_bounds (z : ℚ) (hz : 1 ≤ z) :
      (lower z n : ℝ) ≤ log (z : ℝ) ∧ log (z : ℝ) ≤ (upper z n : ℝ) := by
    have h := W1Bounds.log_mem_Icc (show (1 : ℝ) ≤ (z : ℝ) by exact_mod_cast hz) n
    constructor
    · simpa [lower] using h.1
    · simp only [upper, lower, Rat.cast_add, Rat.cast_mul, Rat.cast_ofNat, Rat.cast_div,
        Rat.cast_sub, Rat.cast_one, Rat.cast_pow, Rat.cast_sum, Rat.cast_natCast]
      linarith only [h.2]
  have hlog : log (x : ℝ) = (k : ℝ) * log 2 + log (y : ℝ) := by
    rw [hx]
    push_cast
    rw [log_mul (by positivity) (by exact_mod_cast (show y ≠ 0 by linarith)), log_zpow]
  obtain ⟨hl₂, hu₂⟩ := cast_bounds 2 (by norm_num)
  norm_num at hl₂ hu₂
  obtain ⟨hly, huy⟩ := cast_bounds y hy
  rw [hlog]
  by_cases hk : k < 0
  · simp only [hk, if_true]
    have hk' : (k : ℝ) ≤ 0 := by exact_mod_cast hk.le
    exact ⟨add_le_add (mul_le_mul_of_nonpos_left hu₂ hk') hly,
      add_le_add (mul_le_mul_of_nonpos_left hl₂ hk') huy⟩
  · simp only [hk, if_false]
    have hk' : (0 : ℝ) ≤ (k : ℝ) := by exact_mod_cast le_of_not_gt hk
    exact ⟨add_le_add (mul_le_mul_of_nonneg_left hl₂ hk') hly,
      add_le_add (mul_le_mul_of_nonneg_left hu₂ hk') huy⟩

end UnivariateML.CT1RationalLog

end
