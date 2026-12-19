module

public import Asymptotics.Families.GenBetaRidgeEscape
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # Polynomial exponents of the fitted ridge shapes

Write p = λ / a. The logarithmic exponent of p is the negative of
the power exponent up to vanishing error. The exponent of |q - 1|
is half the power exponent minus one half. Both approximations hold
simultaneously for every winner.

## Deviations

The data are standardized log distances. These estimates relate the
exponents to the random fitted power and do not use its limiting law.
-/

public section
open Real Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
open Face

private theorem log_shape_bound {n : ℕ} {a q : ℝ} (hn : 0 < n) (ha : 0 < a) (hq : q ≠ 1)
    (hr : 4 ≤ radius n) (hc : |log info - log 2| ≤ radius n)
    (hl : 1 ≤ n * info / (2 * a) * (q - 1) ^ 2)
    (hu : n * info / (2 * a) * (q - 1) ^ 2 ≤ (radius n) ^ 2) :
    |2 * log |q - 1| - (log a - log n)| ≤ 3 * radius n := by
  have hi := info_pos
  have hp : 0 < radius n := by linarith
  have h₁ := log_nonneg hl
  have h₂ := log_le_log (one_pos.trans_le hl) hu
  rw [log_pow] at h₂
  have he : log (n * info / (2 * a) * (q - 1)^2) =
      2 * log |q - 1| - (log a - log n) + (log info - log 2) := by
    rw [log_mul (by positivity) (pow_ne_zero _ (sub_ne_zero.mpr hq)),
      log_div (by positivity) (by positivity), log_mul (by positivity) hi.ne',
      log_mul (by norm_num) ha.ne', log_pow, log_abs]
    norm_num
    ring
  rw [he] at h₁ h₂
  norm_num only [Nat.cast_ofNat] at h₂
  obtain ⟨hc₁, hc₂⟩ := abs_le.mp hc
  exact abs_le.mpr ⟨by linarith, by linarith [log_le_sub_one_of_pos hp]⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exponents (s : IIDSample P (expMeasure 1)) {δ : ℝ} (hd : 0 < δ) :
    ∀ᶠ i in highProbability P, ∀ a l q : ℝ,
      Winner (fun j : Fin i.1 ↦ s.obs j i.2) a l q →
        |log (l / a) / log i.1 - (-(log a / log i.1))| < δ ∧
        |log |q - 1| / log i.1 - (log a / log i.1 - 1) / 2| < δ := by
  obtain ⟨err, he, hq, hs⟩ := selection s
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  have hr : Tendsto (fun n : ℕ ↦ radius n / log n) atTop (𝓝 0) := by
    simpa only [radius, Function.comp_def, Real.rpow_one] using
      (isLittleO_log_rpow_atTop one_pos).tendsto_div_nhds_zero.comp hlog
  filter_upwards [hs 1 one_pos, escape s 0 (show (0 : ℝ) < 1 / 2 by norm_num), scan_upper s,
    highProbability_atTop P (he.eventually (gt_mem_nhds one_pos)),
    highProbability_atTop P (hq.eventually (gt_mem_nhds one_pos)),
    highProbability_atTop P (radius_atTop.eventually (eventually_ge_atTop 4)),
    highProbability_atTop P (radius_atTop.eventually (eventually_ge_atTop |log info - log 2|)),
    highProbability_atTop P (hr.eventually (gt_mem_nhds (half_pos hd))),
    highProbability_atTop P (hlog.eventually (eventually_gt_atTop 0)),
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with i hsel hesc hscan herr hshape hr₀ hc hδ hl hn a l q hw
  change 0 < log i.1 at hl
  rw [div_lt_iff₀ hl] at hδ
  have h := hsel.2 a l q hw
  constructor
  · obtain ⟨hl₁, hl₂⟩ := abs_lt.mp (hesc a l q hw).2.2.1
    have h₁ := log_le_log (show (0 : ℝ) < 2⁻¹ by norm_num) (show (2 : ℝ)⁻¹ ≤ l by linarith)
    rw [log_inv] at h₁
    have h₂ := log_le_sub_one_of_pos hw.2.1
    rw [log_div hw.2.1.ne' hw.1.ne', sub_div, sub_neg_eq_add, sub_add_cancel,
      abs_div, abs_of_pos hl, div_lt_iff₀ hl]
    have := log_le_sub_one_of_pos (show (0 : ℝ) < 2 by norm_num)
    exact abs_lt.mpr ⟨by linarith, by linarith⟩
  · have hu := hscan a (by simpa only [powers, exp_log hw.1] using
      (Set.mem_image_of_mem exp h.comparison.central))
    have hu' := pow_le_pow_left₀ (abs_nonneg _) hu 2
    rw [sq_abs] at hu'
    obtain ⟨hb₁, hb₂⟩ := abs_le.mp h.comparison.shape
    have hb := log_shape_bound hn hw.1 h.off hr₀ hc
      (by linarith only [hb₁, h.improvement, hshape, hr₀])
      (by nlinarith only [hb₂, (abs_le.mp h.comparison.likelihood).2, hu', herr, hshape, hr₀])
    rw [show log |q - 1| / log i.1 - (log a / log i.1 - 1) / 2 =
        (2 * log |q - 1| - (log a - log i.1)) / (2 * log i.1) by field_simp,
      abs_div, abs_of_pos (by positivity : 0 < 2 * log i.1), div_lt_iff₀ (by positivity)]
    linarith only [hb, hδ, hr₀]

#print axioms exponents

end Asymptotics.GenBetaRidge
end
