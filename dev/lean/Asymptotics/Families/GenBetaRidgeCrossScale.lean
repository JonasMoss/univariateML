module

public import Asymptotics.Families.GenBetaRidgeLift
public import Asymptotics.Families.GenBetaRidgeResult
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Scaling the cross moment for separated powers

Both power factors cancel against the square roots in the tilt sizes.
The remaining upper bound vanishes even for weights of order the square
root of the log-log radius.

## Deviations

The cross moment estimate is a premise. The weights are nonnegative.
-/

public section
open Real Filter Topology
namespace Asymptotics.GenBetaRidge

theorem cross_scaled {n : ℕ} {a b w C J : ℝ} (hn : 0 < n) (hl : 0 < log n)
    (ha : 0 < a) (hb : 0 < b) (hc : 0 < C) (hw : 0 ≤ w)
    (hw' : w ≤ 2 * sqrt (radius n)) (hr : 0 ≤ radius n)
    (hj : J ≤ C / (log n * sqrt a * sqrt b)) :
    n * (4 * stepSize n a w * stepSize n b w * J) ≤
      16 * C / info * (radius n / log n) := by
  have hi := info_pos
  have hp : 0 < n * info := by positivity
  unfold stepSize
  rw [sqrt_div hp.le, sqrt_div hp.le]
  calc
    _ ≤ n * (4 * (w / (sqrt (n * info) / sqrt a)) *
        (w / (sqrt (n * info) / sqrt b)) * (C / (log n * sqrt a * sqrt b))) := by
      gcongr
    _ = 4 * C / info * (w^2 / log n) := by
      field_simp
      rw [sq_sqrt hp.le]
      ring
    _ ≤ 4 * C / info * ((2 * sqrt (radius n))^2 / log n) := by gcongr
    _ = _ := by rw [mul_pow, sq_sqrt hr]; ring

theorem cross_zero (C : ℝ) :
    Tendsto (fun n : ℕ ↦ 16 * C / info * (radius n / log n)) atTop (𝓝 0) := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  simpa only [Function.comp_def, rpow_one, radius, mul_zero] using
    ((isLittleO_log_rpow_atTop (show (0:ℝ)<1 by norm_num)).tendsto_div_nhds_zero.comp
      hlog).const_mul (16 * C / info)

end Asymptotics.GenBetaRidge
end
