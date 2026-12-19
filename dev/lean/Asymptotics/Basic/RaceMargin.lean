module

public import Asymptotics.Basic.GumbelIncrement

set_option linter.style.header false

/-! # Strict margins for comparing the winning location

Any strict lower bound on a race increment remains valid after moving
the spatial cut a little and raising the lower level a little. The
direction of the spatial shift depends on which side wins.

## Deviations

The spatial cut is interior. No sign condition on the final multiplier
is needed for the continuity argument.
-/

@[expose] public section
open Set Filter Topology
namespace Asymptotics

variable {r d u v b : ℝ}

private theorem margin_level {z : ℝ} (huv : u < v) (hb : b < z - gumbelCDF u * d) :
    ∃ t ∈ Ioo u v, b < z - gumbelCDF t * d := by
  have hc : Continuous (fun t ↦ z - gumbelCDF t * d) := by unfold gumbelCDF; fun_prop
  have he : ∀ᶠ t in 𝓝[>] u, t ∈ Ioo u v ∧ b < z - gumbelCDF t * d := by
    filter_upwards [self_mem_nhdsWithin, mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds huv),
      hc.continuousWithinAt.tendsto.eventually (lt_mem_nhds hb)] with t ht ht' hz
    exact ⟨⟨ht, ht'⟩, hz⟩
  exact he.exists

private theorem margin_cut {s : Set ℝ} [NeBot (𝓝[s] r)] {x y : ℝ}
    (hr : r ∈ Ioo (0 : ℝ) 1) (huv : u < v)
    (hb : b < (raceCDF (r / 2) x y - gumbelCDF u) * d) :
    ∃ h ∈ Icc (0 : ℝ) 1, h ∈ s ∧
      ∃ t ∈ Ioo u v, b < raceCDF (h / 2) x y * d - gumbelCDF t * d := by
  rw [sub_mul] at hb
  have hc : Continuous (fun h ↦ raceCDF (h / 2) x y * d - gumbelCDF u * d) := by
    unfold raceCDF
    fun_prop
  have he : ∀ᶠ h in 𝓝[s] r, h ∈ Icc (0 : ℝ) 1 ∧ h ∈ s ∧
      b < raceCDF (h / 2) x y * d - gumbelCDF u * d := by
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Icc_mem_nhds hr.1 hr.2), self_mem_nhdsWithin,
      hc.continuousWithinAt.tendsto.eventually (lt_mem_nhds hb)] with h hh hs hz
    exact ⟨hh, hs, hz⟩
  obtain ⟨h, hh, hs, hz⟩ := he.exists
  exact ⟨h, hh, hs, margin_level huv hz⟩

theorem race_margin (hr : r ∈ Ioo (0 : ℝ) 1) (huv : u < v)
    (hb : b < (raceCDF (r / 2) v u - gumbelCDF u) * d) :
    ∃ h ∈ Icc (0 : ℝ) 1, h < r ∧
      ∃ t ∈ Ioo u v, b < raceCDF (h / 2) v u * d - gumbelCDF t * d := by
  exact margin_cut (s := Iio r) hr huv hb

theorem race_margin_right (hr : r ∈ Ioo (0 : ℝ) 1) (huv : u < v)
    (hb : b < (raceCDF (1 - r / 2) v u - gumbelCDF u) * d) :
    ∃ h ∈ Icc (0 : ℝ) 1, r < h ∧
      ∃ t ∈ Ioo u v, b < raceCDF (h / 2) u v * d - gumbelCDF t * d := by
  rw [race_swap] at hb
  exact margin_cut (s := Ioi r) hr huv hb

end Asymptotics
end
