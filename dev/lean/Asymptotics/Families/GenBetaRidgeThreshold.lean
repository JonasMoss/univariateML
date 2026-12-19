module

public import Asymptotics.Families.GenBetaRidgeComparison
public import Asymptotics.Families.GenBetaRidgeLevel
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Resolution at the ridge extreme-value threshold

Two fixed distinct normalized levels eventually accommodate two
comparison shifts. The log-power scan mesh is also fine enough for
the Gaussian excursion lower bound.

## Deviations

Both assertions are pointwise in the normalized level.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GenBetaRidge

theorem level_bound (x : ℝ) :
    ∀ᶠ n in atTop, (level x n) ^ 2 ≤ 3 * radius n ∧ level x n ≤ radius n := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [level_sq x, hlog.eventually (eventually_gt_atTop 0),
    radius_atTop.eventually (eventually_ge_atTop (2 * (log frequency - log π + x))),
    radius_atTop.eventually (eventually_ge_atTop 3)] with n hs hn hr h3
  change 0 < log n at hn
  rw [log_div (mul_pos hn frequency_pos).ne' pi_pos.ne', log_mul hn.ne' frequency_pos.ne'] at hs
  have hu : (level x n) ^ 2 ≤ 3 * radius n := by
    unfold radius at *
    linarith only [hs, hr]
  refine ⟨hu, ?_⟩
  nlinarith only [hu, h3]

theorem level_gap {x y : ℝ} (hxy : x < y) :
    ∀ᶠ n in atTop, level x n + 2 * padding n ≤ level y n := by
  filter_upwards [level_sq x, level_sq y, level_bound x, level_bound y,
    (level_top x).eventually (eventually_gt_atTop 0),
    (level_top y).eventually (eventually_gt_atTop 0),
    (radius_atTop.const_div_atTop 4).eventually (gt_mem_nhds
      (show 0 < 2 * (y - x) by linarith))] with n hx hy hu hv h₁ h₂ hr
  have hp := h₁.trans_le hu.2
  rw [← le_sub_iff_add_le']
  apply le_of_mul_le_mul_right _ (add_pos h₂ h₁)
  calc
    _ ≤ 2 * padding n * (radius n + radius n) := by
      exact mul_le_mul_of_nonneg_left (add_le_add hv.2 hu.2) (by unfold padding; positivity)
    _ = 4 / radius n := by unfold padding; field_simp; ring
    _ ≤ 2 * (y - x) := hr.le
    _ = _ := by linarith only [hx, hy]

theorem mesh_level (x : ℝ) :
    ∀ᶠ n : ℕ in atTop, 1 / sqrt (log n) ≤ 1 / (level x n) ^ 2 := by
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have ht : Tendsto (fun n ↦ radius n / sqrt (log n)) atTop (𝓝 0) := by
    simpa only [Function.comp_def, radius, Real.sqrt_eq_rpow] using
      (isLittleO_log_rpow_atTop (show (0 : ℝ) < 1 / 2 by norm_num)).tendsto_div_nhds_zero.comp
        hlog
  filter_upwards [level_bound x, (level_top x).eventually (eventually_gt_atTop 0),
    hlog.eventually (eventually_gt_atTop 0),
    ht.eventually (gt_mem_nhds (show (0 : ℝ) < 1 / 3 by norm_num))] with n hu hl hn hr
  change 0 < log n at hn
  exact one_div_le_one_div_of_le (by positivity) (hu.1.trans (by
    linarith only [(div_lt_iff₀ (sqrt_pos.mpr hn)).mp hr]))

end Asymptotics.GenBetaRidge
end
