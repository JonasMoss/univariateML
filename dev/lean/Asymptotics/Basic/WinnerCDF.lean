module

public import Asymptotics.Basic.GumbelIncrement
import Mathlib.Order.LiminfLimsup
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Identifying a winner's subdistribution from lower increment bounds

The pointwise lower limit inherits the increment bound. Applying the
Gumbel increment theorem to this lower limit gives a lower bound for
each of two winners. When their sum converges to the total mass,
the bounds determine both limits.

## Deviations

The two winner probabilities are bounded functions of the level and
sample size. Increment estimates are pointwise at fixed levels.
-/

public section
open Set Filter Topology
namespace Asymptotics

theorem winner_lower {p d : ℝ} (hp : p ∈ Icc (0 : ℝ) 1) (hd : 0 ≤ d)
    {f : ℝ → ℕ → ℝ} (hb : ∀ x n, f x n ∈ Icc (0 : ℝ) 1)
    (hi : ∀ u v : ℝ, u < v → ∀ z : ℝ, z < (raceCDF p v u - gumbelCDF u) * d →
      ∀ᶠ n in atTop, z ≤ f v n - f u n)
    (x z : ℝ) (hz : z < p * gumbelCDF x * d) : ∀ᶠ n in atTop, z ≤ f x n := by
  let F (u : ℝ) := liminf (f u) atTop
  have hl (u : ℝ) : atTop.IsBoundedUnder (· ≥ ·) (f u) :=
    isBoundedUnder_of_eventually_ge (Eventually.of_forall fun n ↦ (hb u n).1)
  have hu (u : ℝ) : atTop.IsCoboundedUnder (· ≥ ·) (f u) :=
    (isBoundedUnder_of_eventually_le (Eventually.of_forall fun n ↦ (hb u n).2)).isCoboundedUnder_ge
  have hn (u : ℝ) : 0 ≤ F u :=
    le_liminf_of_le (hu u) (Eventually.of_forall fun n ↦ (hb u n).1)
  have hF (u v : ℝ) (huv : u < v) : (raceCDF p v u - gumbelCDF u) * d ≤ F v - F u := by
    rw [le_sub_iff_add_le]
    apply le_of_forall_lt_imp_le_of_dense
    intro a ha
    obtain ⟨b, hb, hb'⟩ := exists_between (sub_lt_iff_lt_add.mpr ha)
    apply le_liminf_of_le (hu v)
    have hlt : a - b < F u := by linarith only [hb]
    filter_upwards [hi u v huv b hb', eventually_lt_of_lt_liminf hlt (hl u)] with n h₁ h₂
    linarith only [h₁, h₂]
  exact (eventually_lt_of_lt_liminf (hz.trans_le (gum_lower hp hd F hn hF x)) (hl x)).mono
    fun _ h ↦ h.le

theorem winner_limit {p d : ℝ} (hp : p ∈ Icc (0 : ℝ) 1) (hd : 0 ≤ d)
    {f g : ℝ → ℕ → ℝ} (hb : ∀ x n, f x n ∈ Icc (0 : ℝ) 1)
    (hg : ∀ x n, g x n ∈ Icc (0 : ℝ) 1)
    (hi : ∀ u v : ℝ, u < v → ∀ z : ℝ, z < (raceCDF p v u - gumbelCDF u) * d →
      ∀ᶠ n in atTop, z ≤ f v n - f u n)
    (hj : ∀ u v : ℝ, u < v → ∀ z : ℝ, z < (raceCDF (1 - p) v u - gumbelCDF u) * d →
      ∀ᶠ n in atTop, z ≤ g v n - g u n)
    (hsum : ∀ x, Tendsto (fun n ↦ f x n + g x n) atTop (𝓝 (gumbelCDF x * d)))
    (x : ℝ) : Tendsto (f x) atTop (𝓝 (p * gumbelCDF x * d)) := by
  refine tendsto_order.mpr ⟨?_, ?_⟩
  · intro a ha
    obtain ⟨b, hb', hlt⟩ := exists_between ha
    exact (winner_lower hp hd hb hi x b hlt).mono fun _ h ↦ hb'.trans_le h
  · intro a ha
    have hq : 1 - p ∈ Icc (0 : ℝ) 1 := ⟨sub_nonneg.mpr hp.2, sub_le_self _ hp.1⟩
    have hlt : gumbelCDF x * d - a < (1 - p) * gumbelCDF x * d := by linarith only [ha]
    obtain ⟨b, hb', hle⟩ := exists_between hlt
    filter_upwards [winner_lower hq hd hg hj x b hle,
      (hsum x).eventually (gt_mem_nhds (sub_lt_iff_lt_add.mp hb'))] with n h₁ h₂
    linarith only [h₁, h₂]

end Asymptotics
end
