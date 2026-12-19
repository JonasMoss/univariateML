module

public import Asymptotics.Families.GenBetaRidgeThreshold

set_option linter.style.header false

/-! # Stability of the ridge CDF under threshold padding

A fixed change of the Gumbel coordinate absorbs two applications of
the finite Gaussian comparison.

## Deviations

This is a statement about marginal probabilities. No assumption of
a joint coupling of all levels is required.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

theorem padded_limit {p : ℕ → ℝ} {q : ℕ → ℝ → ℝ} {err : ℕ → ℝ} {x : ℝ}
    {F : ℝ → ℝ} (hF : ContinuousAt F x)
    (hq : ∀ y, Tendsto (fun n ↦ q n (level y n)) atTop (𝓝 (F y)))
    (hmono : ∀ n, Monotone (q n))
    (he : Tendsto err atTop (𝓝 0))
    (h : ∀ᶠ n in atTop,
      q n (level x n - 2 * padding n) - err n ≤ p n ∧
      p n ≤ q n (level x n + 2 * padding n) + err n) :
    Tendsto p atTop (𝓝 (F x)) := by
  rw [tendsto_order]
  constructor
  · intro z hz
    obtain ⟨y, hy, hy'⟩ := ((eventually_mem_nhdsWithin (s := Iio x)).and
      ((hF.tendsto.mono_left nhdsWithin_le_nhds).eventually (lt_mem_nhds hz))).exists
    have ht := (hq y).sub he
    rw [sub_zero] at ht
    filter_upwards [h, level_gap hy, ht.eventually (lt_mem_nhds hy')] with n hn hg hn'
    exact hn'.trans_le ((sub_le_sub (hmono n (le_sub_iff_add_le.mpr hg)) le_rfl).trans hn.1)
  · intro z hz
    obtain ⟨y, hy, hy'⟩ := ((eventually_mem_nhdsWithin (s := Ioi x)).and
      ((hF.tendsto.mono_left nhdsWithin_le_nhds).eventually (gt_mem_nhds hz))).exists
    have ht := (hq y).add he
    rw [add_zero] at ht
    filter_upwards [h, level_gap hy, ht.eventually (gt_mem_nhds hy')] with n hn hg hn'
    exact hn.2.trans_lt ((add_le_add (hmono n hg) le_rfl).trans_lt hn')

end
end Asymptotics.GenBetaRidge
end
