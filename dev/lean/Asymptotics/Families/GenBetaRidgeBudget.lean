module

public import Asymptotics.Families.GenBetaRidgeWindow
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Vanishing comparison costs on the log-power grid

At smoothing width one over the squared log log radius and grid size
of order (log n) raised to the power 3/2, both moment costs vanish.

## Deviations

This is the deterministic asymptotic bound. Verifying the corresponding
moment and smooth-test bounds for a comparison is a separate step.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GenBetaRidge
noncomputable section

def compareError (D K A : ℝ) (n : ℕ) :=
  (D / (1 / (radius n) ^ 2)) ^ 2 * (A * log n * sqrt (log n)) ^ 2 * (K / (log n) ^ 5) +
  (D / (1 / (radius n) ^ 2)) ^ 3 * (A * log n * sqrt (log n)) ^ 3 *
    ((K * sqrt n / (log n) ^ 5) / sqrt n)

theorem compareError_zero (D K A : ℝ) : Tendsto (compareError D K A) atTop (𝓝 0) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have h₂ : Tendsto (fun n ↦ radius n ^ 4 / (log n) ^ 2) atTop (𝓝 0) := by
    simpa only [Function.comp_def, radius, Real.rpow_ofNat] using
      (isLittleO_log_rpow_rpow_atTop 4 (show (0:ℝ) < 2 by norm_num)).tendsto_div_nhds_zero.comp
        hlog
  have h₃ : Tendsto (fun n ↦ radius n ^ 6 / sqrt (log n)) atTop (𝓝 0) := by
    simpa only [Function.comp_def, radius, Real.rpow_ofNat, Real.sqrt_eq_rpow] using
      (isLittleO_log_rpow_rpow_atTop 6 (show (0:ℝ) < 1 / 2 by norm_num)).tendsto_div_nhds_zero.comp
        hlog
  have h := (h₂.const_mul (D ^ 2 * A ^ 2 * K)).add (h₃.const_mul (D ^ 3 * A ^ 3 * K))
  rw [mul_zero, mul_zero, zero_add] at h
  refine h.congr' ?_
  filter_upwards [hlog.eventually (eventually_gt_atTop 0), eventually_gt_atTop (0 : ℕ)]
    with n hl hn
  change 0 < log n at hl
  unfold compareError
  simp only [one_div, div_inv_eq_mul]
  generalize radius n = r
  generalize log n = x at *
  have he : 0 < sqrt x := by positivity
  generalize hh : sqrt x = y at *
  have hs : x = y ^ 2 := by rw [← hh, sq_sqrt hl.le]
  rw [hs]
  field_simp

end
end Asymptotics.GenBetaRidge
end
