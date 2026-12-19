module

public import Mathlib.Analysis.SpecialFunctions.Trigonometric.Basic

set_option linter.style.header false

/-! # Matching the two cosine comparison constants

For a given pair of comparison frequencies we can choose a common
block width. The lower constant approaches the comparison constant
as the gap shrinks at that fixed width. The frequencies can then
approach the target from either side.

## Deviations

The hypotheses are eventual scalar bounds. No uniformity in the
block width, gap or comparison frequency is assumed.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.BlockPacking

theorem block_squeeze {a : ℕ → ℝ} {k m : ℝ} (hk : 0 < k)
    (h : ∀ p q : ℝ, 0 < p → p < k → k < q → ∃ d > (0 : ℝ),
      (∀ z : ℝ, m * (q / (2 * π)) < z → ∀ᶠ n in atTop, a n < z) ∧
      (∀ g : ℝ, 0 < g → g < d → ∀ z : ℝ, z < m * (p * (d - g) / (2 * π * d)) →
        ∀ᶠ n in atTop, z < a n)) :
    Tendsto a atTop (𝓝 (m * (k / (2 * π)))) := by
  have hc : Continuous (fun x : ℝ ↦ m * (x / (2 * π))) := by fun_prop
  apply tendsto_order.mpr
  constructor
  · intro z hz
    have hp : ∀ᶠ p in 𝓝[<] k, 0 < p ∧ p < k ∧ z < m * (p / (2 * π)) := by
      filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds hk), self_mem_nhdsWithin,
        (hc.continuousWithinAt.tendsto.eventually (lt_mem_nhds hz))] with p h₁ h₂ h₃
      exact ⟨h₁, h₂, h₃⟩
    obtain ⟨p, hp₀, hpk, hpz⟩ := hp.exists
    obtain ⟨d, hd, _, hl⟩ := h p (k + 1) hp₀ hpk (lt_add_one k)
    have hc' : Continuous (fun g : ℝ ↦ m * (p * (d - g) / (2 * π * d))) := by fun_prop
    have hz' : z < m * (p * (d - 0) / (2 * π * d)) := by
      rwa [sub_zero, mul_div_mul_right _ _ hd.ne']
    have hg : ∀ᶠ g in 𝓝[>] (0 : ℝ), 0 < g ∧ g < d ∧
        z < m * (p * (d - g) / (2 * π * d)) := by
      filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds hd),
        (hc'.continuousWithinAt.tendsto.eventually (lt_mem_nhds hz'))] with g h₁ h₂ h₃
      exact ⟨h₁, h₂, h₃⟩
    obtain ⟨g, hg₀, hgd, hgz⟩ := hg.exists
    exact hl g hg₀ hgd z hgz
  intro z hz
  have hq : ∀ᶠ q in 𝓝[>] k, k < q ∧ m * (q / (2 * π)) < z := by
    filter_upwards [self_mem_nhdsWithin,
      (hc.continuousWithinAt.tendsto.eventually (gt_mem_nhds hz))] with q h₁ h₂
    exact ⟨h₁, h₂⟩
  obtain ⟨q, hkq, hqz⟩ := hq.exists
  obtain ⟨_, _, hu, _⟩ := h (k / 2) q (half_pos hk) (half_lt_self hk) hkq
  exact hu z hqz

end Asymptotics.BlockPacking
end
