module

public import Mathlib.Topology.Instances.Real.Lemmas
import Mathlib.Topology.Algebra.Order.Field

set_option linter.style.header false

/-! # Extending uniform mark limits to all real thresholds

Pointwise limits in the interior determine both tails when the
subdistribution is monotone and its total mass has the matching
asymptotic upper bound.

## Deviations

The upper bound is uniform over thresholds. No rate or uniformity
is required of the interior limits.
-/

public section
open Set Filter Topology
namespace Asymptotics

theorem uniform_mark {f : ℝ → ℕ → ℝ} {d : ℝ}
    (hi : ∀ r ∈ Ioo (0 : ℝ) 1, Tendsto (f r) atTop (𝓝 (r / 2 * d)))
    (hn : ∀ r n, 0 ≤ f r n) (hm : ∀ n, Monotone (fun r ↦ f r n))
    (hu : ∀ b : ℝ, 1 / 2 * d < b → ∀ᶠ n in atTop, ∀ r, f r n ≤ b)
    (r : ℝ) : Tendsto (f r) atTop (𝓝 (max 0 (min 1 r) / 2 * d)) := by
  rcases le_or_gt r 0 with hr | hr
  · rw [max_eq_left ((min_le_right 1 r).trans hr), zero_div, zero_mul]
    refine tendsto_order.mpr ⟨fun a ha ↦ Eventually.of_forall fun n ↦ ha.trans_le (hn r n), ?_⟩
    intro b hb
    have ht : Tendsto (fun s : ℝ ↦ s / 2 * d) (𝓝[>] 0) (𝓝 0) := by
      have h : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) :=
        tendsto_id.mono_left nhdsWithin_le_nhds
      simpa using (h.div_const 2).mul_const d
    have hs : ∀ᶠ s in 𝓝[>] (0 : ℝ), s ∈ Ioo (0 : ℝ) 1 :=
      Ioo_mem_nhdsGT zero_lt_one
    obtain ⟨s, hs, hsb⟩ := (hs.and (ht.eventually (gt_mem_nhds hb))).exists
    exact ((hi s hs).eventually (gt_mem_nhds hsb)).mono fun n h ↦
      lt_of_le_of_lt (hm n (hr.trans hs.1.le)) h
  rcases lt_or_ge r 1 with hr' | hr'
  · rw [min_eq_right hr'.le, max_eq_right hr.le]
    exact hi r ⟨hr, hr'⟩
  rw [min_eq_left hr', max_eq_right zero_le_one]
  refine tendsto_order.mpr ⟨?_, ?_⟩
  · intro a ha
    have ht : Tendsto (fun s : ℝ ↦ s / 2 * d) (𝓝[<] 1) (𝓝 (1 / 2 * d)) :=
      ((tendsto_id.mono_left (nhdsWithin_le_nhds (s := Iio (1 : ℝ)))).div_const 2).mul_const d
    have hs : ∀ᶠ s in 𝓝[<] (1 : ℝ), s ∈ Ioo (0 : ℝ) 1 :=
      Ioo_mem_nhdsLT zero_lt_one
    obtain ⟨s, hs, has⟩ := (hs.and (ht.eventually (lt_mem_nhds ha))).exists
    exact ((hi s hs).eventually (lt_mem_nhds has)).mono fun n h ↦
      lt_of_lt_of_le h (hm n (hs.2.le.trans hr'))
  · intro b hb
    obtain ⟨c, hc, hcb⟩ := exists_between hb
    exact (hu c hc).mono fun n h ↦ (h r).trans_lt hcb

end Asymptotics
end
