module

public import Asymptotics.Families.GenBetaRidgeDerivative
public import Asymptotics.Families.GenBetaRidgeWindow

set_option linter.style.header false

/-! # Level and block size for the stationary Gaussian scan

The frequency is the square root of the derivative variance. For a scan
of length log n the threshold normalizes the two-sided crossing intensity
to exp (-x). The block length diverges at most polynomially in the level.

## Deviations

These deterministic identities apply for all sufficiently large sample
sizes. The distribution of the maximum requires separate excursion bounds.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def frequency := sqrt (2 * deriv psi 1 / info - 5 / 4)

theorem frequency_pos : 0 < frequency := sqrt_pos.mpr stationary_deriv_pos

theorem frequency_sq : frequency ^ 2 = 2 * deriv psi 1 / info - 5 / 4 :=
  sq_sqrt stationary_deriv_pos.le

def level (x : ℝ) (n : ℕ) := sqrt (2 * (log (log n * frequency / π) + x))

def blockLength (n : ℕ) := (log (log n)) ^ 2

private theorem level_arg_le (x : ℝ) :
    ∀ᶠ n : ℕ in atTop, radius n ≤ 2 * (log (log n * frequency / π) + x) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [hlog.eventually (eventually_gt_atTop 0),
    radius_atTop.eventually (eventually_ge_atTop (-2 * (log frequency - log π + x)))]
    with n hn hr
  change 0 < log n at hn
  rw [log_div (mul_pos hn frequency_pos).ne' pi_pos.ne', log_mul hn.ne' frequency_pos.ne']
  unfold radius at *
  linarith

theorem level_top (x : ℝ) : Tendsto (level x) atTop atTop :=
  tendsto_sqrt_atTop.comp (tendsto_atTop_mono' _ (level_arg_le x) radius_atTop)

theorem blockLength_top : Tendsto blockLength atTop atTop :=
  (tendsto_pow_atTop (show 2 ≠ 0 by decide)).comp radius_atTop

theorem level_sq (x : ℝ) :
    ∀ᶠ n : ℕ in atTop, (level x n) ^ 2 = 2 * (log (log n * frequency / π) + x) := by
  filter_upwards [level_arg_le x, radius_atTop.eventually (eventually_ge_atTop 0)]
    with n hn hr
  exact sq_sqrt (hr.trans hn)

theorem blockLength_le (x : ℝ) :
    ∀ᶠ n : ℕ in atTop, blockLength n ≤ (level x n) ^ 6 := by
  filter_upwards [level_arg_le x, level_sq x, radius_atTop.eventually (eventually_ge_atTop 0),
    (level_top x).eventually (eventually_ge_atTop 1)] with n hn hs hr hl
  rw [← hs] at hn
  calc
    blockLength n ≤ ((level x n) ^ 2) ^ 2 := pow_le_pow_left₀ hr hn _
    _ ≤ (level x n) ^ 6 := by rw [← pow_mul]; exact pow_le_pow_right₀ hl (by decide)

theorem exp_level (x : ℝ) :
    ∀ᶠ n : ℕ in atTop, exp ((level x n) ^ 2 / 2) = log n * frequency / π * exp x := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [level_sq x, hlog.eventually (eventually_gt_atTop 0)] with n hs hn
  change 0 < log n at hn
  rw [hs, mul_div_cancel_left₀ _ (by norm_num : (2 : ℝ) ≠ 0), exp_add,
    exp_log (div_pos (mul_pos hn frequency_pos) pi_pos)]

#print axioms frequency_pos
#print axioms level_top
#print axioms blockLength_top
#print axioms blockLength_le
#print axioms exp_level

end
end Asymptotics.GenBetaRidge
end
