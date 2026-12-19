module

public import Asymptotics.Families.GenBetaRidgeIntensity

set_option linter.style.header false

/-! # A uniform bound for excursions on omitted intervals

Cover a translated interval by arcs of a fixed length. The upper arc
estimate at zero angular margin gives a bound independent of the number
of sampled grid points. This also covers a singleton interval.

## Deviations

The bound is intentionally coarse. It needs no lower bound on the
grid density or the interval length.
-/

public section
open Real Set Filter MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
open BlockPacking

private theorem short_cover :
    ∃ d > (0 : ℝ), ∀ {J : Type} [Fintype J] (t : J → ℝ) (T u : ℝ),
      (∀ j, t j ∈ Icc 0 T) → 0 ≤ u →
      blockProb t signs u ≤ 2 * ((↑(count T d + 1) : ℝ) * (2 * exp (-(u ^ 2) / 2))) := by
  have hf := frequency_pos
  obtain ⟨d, hd, hq, ha⟩ := arc_bounds.{0} (half_pos hf)
    (by rw [← frequency_sq]; nlinarith) (show 0 < 2 * frequency by positivity)
    (by rw [← frequency_sq]; nlinarith)
  refine ⟨d, hd, ?_⟩
  intro J _ t T u ht hu
  nth_rw 1 [show (2 : ℝ) = Fintype.card Bool by simp]
  refine blocks_upper t signs hd ht ?_
  intro U _ c hU s
  rw [hit_prob _ _ (signs_abs s) _ c]
  have hh := (ha 0 d hd.le le_rfl (fun j : U ↦ t j - c) hU u hu).2
    0 le_rfl (half_pos pi_pos)
  simp only [zero_add, mul_zero, add_zero, cos_zero, div_one] at hh
  refine hh.trans ?_
  have hs : 2 * frequency * d / (2 * π) ≤ 1 := by
    rw [div_le_iff₀ (by positivity)]
    linarith [pi_pos]
  linarith [mul_le_mul_of_nonneg_right hs (exp_pos (-(u ^ 2) / 2)).le]

theorem small_block (x : ℝ) :
    ∃ C > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ {J : Type} [Fintype J] (t : J → ℝ) (c T : ℝ),
      0 ≤ T → (∀ j, t j - c ∈ Icc 0 T) →
      blockProb t signs (level x n) ≤ C * (T + 1) / log n := by
  obtain ⟨d, hd, h⟩ := short_cover
  have hf := frequency_pos
  refine ⟨4 * (1 / d + 1) * π / (frequency * exp x), by positivity, ?_⟩
  have hlog := tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [exp_level x, hlog.eventually (eventually_gt_atTop 0)] with n he hn
  change 0 < log n at hn
  intro J _ t c T hT ht
  have hl : HasLaw id (blockLaw (fun j ↦ t j - c)) (blockLaw t) :=
    grid_translate id c (by simp)
  have hb : blockLaw t = blockLaw (fun j ↦ t j - c) := Measure.map_id.symm.trans hl.map_eq
  unfold blockProb
  rw [hb]
  refine (h _ T (level x n) ht (sqrt_nonneg _)).trans ?_
  have hc : (↑(count T d + 1) : ℝ) ≤ (1 / d + 1) * (T + 1) := by
    rw [Nat.cast_add, Nat.cast_one, count]
    linarith [Nat.floor_le (div_nonneg hT hd.le), show 0 < 1 / d by positivity,
      show 1 / d * T = T / d by ring]
  refine (mul_le_mul_of_nonneg_left (mul_le_mul_of_nonneg_right hc (by positivity))
    (by norm_num : (0 : ℝ) ≤ 2)).trans ?_
  rw [neg_div, exp_neg, he]
  exact le_of_eq (by field_simp; ring)

end Asymptotics.GenBetaRidge
end
