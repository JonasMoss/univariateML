module

public import Asymptotics.Families.EdgeBound

set_option linter.style.header false

/-! # Confinement of half-face maximizers

An asymptotic rate of one makes a grid of any mesh strictly above one
an upper bound on arrivals after a finite translation. Choosing the mesh
below the integrated slope forces the criterion down as the join grows.

## Deviations

This is a deterministic theorem for the infinite limiting criterion.
The loss is monotone on the half-line and normalized in the units of
the arrival process. No distribution or independence is required.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.ThinEdge

/-- Arrival zero is the first point. -/
def UnitRate (Y : ℕ → ℝ) : Prop :=
  Tendsto (fun i : ℕ ↦ Y i / ((i : ℝ) + 1)) atTop (𝓝 1)

variable {Y : ℕ → ℝ} {L : ℝ → ℝ}

theorem UnitRate.diverges (h : UnitRate Y) : Tendsto Y atTop atTop := by
  have ht : Tendsto (fun i : ℕ ↦ (i : ℝ) + 1) atTop atTop :=
    tendsto_atTop_add_const_right _ _ tendsto_natCast_atTop_atTop
  apply (Tendsto.pos_mul_atTop zero_lt_one h ht).congr'
  exact Eventually.of_forall fun i ↦ div_mul_cancel₀ _ (by positivity)

theorem UnitRate.upper (h : UnitRate Y) {r : ℝ} (hr : 1 < r) :
    ∃ M : ℝ, ∀ i : ℕ, Y i ≤ M + r * i := by
  obtain ⟨N, hN⟩ := eventually_atTop.mp (h.eventually (gt_mem_nhds hr))
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image (Finset.range (N + 1))
    (fun i ↦ Y i - r * i) (Finset.nonempty_range_iff.mpr (by omega))
  refine ⟨max r (Y j - r * j), fun i ↦ ?_⟩
  rw [← sub_le_iff_le_add]
  by_cases hi : i < N
  · exact le_max_of_le_right (hj i (Finset.mem_range.mpr (by omega)))
  apply le_max_of_le_left
  have hi' : Y i / ((i : ℝ) + 1) < r := hN i (le_of_not_gt hi)
  linarith [(div_lt_iff₀ (by positivity : 0 < (i : ℝ) + 1)).mp hi']

/-- All joins and all positive widths obey one affine inequality. -/
theorem uniform_bound (hc : ContinuousOn L (Ici 0)) (hm : MonotoneOn L (Ici 0))
    (h0 : L 0 = 0) (ht : Tendsto L atTop atTop)
    (hmass : (∫ x in Ioi (0 : ℝ), Real.exp (-L x)) = 1) (hy : UnitRate Y) :
    ∃ r b K : ℝ, 1 < r ∧ r < b ∧ ∀ D A : ℝ, 0 < A →
      r * criterion L Y (some (D, A)) + (b - r) * D + (r - 1) * A ≤ K := by
  obtain ⟨b, hb, hb'⟩ := integral_gain hc ht hmass
  obtain ⟨r, hr, hrb⟩ := exists_between hb
  obtain ⟨M, hM⟩ := hy.upper hr
  exact ⟨r, b, b * (M + r), hr, hrb, fun D _ hA ↦
    criterion_bound hc hm h0 (zero_lt_one.trans hb) hb' (zero_lt_one.trans hr)
      hy.diverges hM D hA⟩

theorem confinement (hc : ContinuousOn L (Ici 0)) (hm : MonotoneOn L (Ici 0))
    (h0 : L 0 = 0) (ht : Tendsto L atTop atTop)
    (hmass : (∫ x in Ioi (0 : ℝ), Real.exp (-L x)) = 1) (hy : UnitRate Y) :
    confined L Y := by
  obtain ⟨r, b, K, hr, hb, hu⟩ := uniform_bound hc hm h0 ht hmass hy
  refine ⟨max 0 ((K - r * Y 0) / (b - r)), ?_⟩
  rintro (_ | ⟨D, A⟩) hi h
  · exact le_max_left _ _
  have hA : 0 < A := hi _ rfl
  apply le_max_of_le_right
  change D ≤ _
  rw [le_div_iff₀ (sub_pos.mpr hb)]
  linarith only [hu D A hA, mul_pos (sub_pos.mpr hr) hA,
    mul_le_mul_of_nonneg_left h (zero_lt_one.trans hr).le]

end Asymptotics.ThinEdge
