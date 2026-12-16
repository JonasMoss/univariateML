module

public import Asymptotics.Families.EdgeClock

set_option linter.style.header false

/-! # A positive probability for a dense arrival path

For a slope strictly larger than the limiting rate, the centered
arrival sequence attains a maximum. Starting the clock at that index
gives the desired upper bound. A countable collection of shifts
preserving the law then gives positivity for the original clock.

## Deviations

The conclusion is a strictly positive probability, with no quantitative
bound. The mesh must exceed one.
-/

public section

open MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.ThinEdge

theorem UnitRate.dense_tail {Y : ℕ → ℝ} (h : UnitRate Y) {r : ℝ} (hr : 1 < r) :
    ∃ k : ℕ, ∀ i : ℕ, Y (k + i) ≤ Y k + r * i := by
  obtain ⟨s, hs, hsr⟩ := exists_between hr
  obtain ⟨M, hM⟩ := h.upper hs
  obtain ⟨N, hN⟩ := exists_nat_gt ((M - Y 0) / (r - s))
  obtain ⟨k, _, hk⟩ := Finset.exists_max_image (Finset.range (N + 1))
    (fun i ↦ Y i - r * i) (Finset.nonempty_range_iff.mpr (by omega))
  refine ⟨k, fun i ↦ ?_⟩
  have hmax : Y (k + i) - r * ((k + i : ℕ) : ℝ) ≤ Y k - r * k := by
    by_cases hi : k + i ≤ N
    · exact hk _ (Finset.mem_range.mpr (by omega))
    apply le_trans _ (hk 0 (Finset.mem_range.mpr (by omega)))
    have hn : (M - Y 0) / (r - s) < ((k + i : ℕ) : ℝ) :=
      hN.trans (Nat.cast_lt.mpr (lt_of_not_ge hi))
    rw [div_lt_iff₀ (sub_pos.mpr hsr)] at hn
    rw [Nat.cast_zero, mul_zero, sub_zero]
    linarith only [hn, hM (k + i)]
  rw [Nat.cast_add] at hmax
  linarith only [hmax]

private theorem clock_shift (w : ℕ → ℝ) (k i : ℕ) :
    clock w (k + i) = (∑ j ∈ Finset.range k, w j) + clock (fun j ↦ w (k + j)) i := by
  rw [clock, add_assoc, Finset.sum_range_add]
  rfl

private theorem shift_preserving (k : ℕ) :
    MeasurePreserving (fun w : ℕ → ℝ ↦ fun i : ℕ ↦ w (k + i)) spacingLaw spacingLaw := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  refine ⟨Measurable.of_eval fun i ↦ measurable_pi_apply (k + i), ?_⟩
  rw [spacingLaw, Measure.map_infinitePi_infinitePi_of_inj
    (show Function.Injective (fun i : ℕ ↦ k + i) from fun _ _ he ↦ Nat.add_left_cancel he)]

theorem clock_dense {r : ℝ} (hr : 1 < r) :
    0 < spacingLaw {w | ∀ i : ℕ, clock w i ≤ clock w 0 + r * i} := by
  by_contra! h
  have hfail : ∀ᵐ w ∂spacingLaw, ¬ ∀ i : ℕ, clock w i ≤ clock w 0 + r * i := by
    rw [ae_iff]
    simpa using bot_unique h
  have hall : ∀ᵐ w ∂spacingLaw, ∀ k : ℕ, ¬ ∀ i : ℕ,
      clock (fun j ↦ w (k + j)) i ≤ clock (fun j ↦ w (k + j)) 0 + r * i :=
    ae_all_iff.mpr fun k ↦ (shift_preserving k).quasiMeasurePreserving.ae hfail
  obtain ⟨w, hw, hbad⟩ := (clock_rate.and hall).exists
  obtain ⟨k, hk⟩ := hw.dense_tail hr
  apply hbad k
  intro i
  have hb := hk i
  have h0 := clock_shift w k 0
  rw [Nat.add_zero] at h0
  rw [clock_shift w k i, h0, add_assoc, add_le_add_iff_left] at hb
  exact hb

end Asymptotics.ThinEdge
