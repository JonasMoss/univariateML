module

public import Asymptotics.Families.EdgeClockDense
public import Asymptotics.Families.Twopiece4GedPathLaw

set_option linter.style.header false

/-! # Slow exponential spacings at a hard SGED edge

The dense clock event controls every partial sum after the first arrival.
Stationarity gives the same assertion for the unshifted spacing sequence.

## Deviations

The bound on the slope is strict. Positivity is qualitative.
-/

public section
open MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedSlow
open ThinEdge

theorem tail_positive {a : ℝ} (ha : 1 < a) :
    0 < stdExpSpace {x | ∀ n : ℕ, ∑ i ∈ Finset.range n, x (i+1) ≤ a * n} := by
  rw [stdExpSpace_def]
  apply lt_of_lt_of_le (clock_dense ha)
  apply measure_mono
  intro x hx n
  have h := hx n
  rw [clock, Finset.sum_range_succ', clock, zero_add, Finset.range_one,
    Finset.sum_singleton] at h
  linarith only [h]

theorem positive {a : ℝ} (ha : 1 < a) :
    0 < stdExpSpace {x | ∀ n : ℕ, ∑ i ∈ Finset.range n, x i ≤ a * n} := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have h : MeasurePreserving (fun x : ℕ → ℝ ↦ fun i : ℕ ↦ x (i+1)) stdExpSpace stdExpSpace := by
    refine ⟨Measurable.of_eval fun i ↦ measurable_pi_apply (i+1), ?_⟩
    rw [stdExpSpace_def, Measure.map_infinitePi_infinitePi_of_inj
      (show Function.Injective (fun i : ℕ ↦ i+1) from Nat.succ_injective)]
  by_contra! hbad
  have hf : ∀ᵐ x ∂stdExpSpace, ¬ ∀ n : ℕ, ∑ i ∈ Finset.range n, x i ≤ a * n := by
    rw [ae_iff]
    simpa using bot_unique hbad
  have h' := h.quasiMeasurePreserving.ae hf
  rw [ae_iff] at h'
  exact (tail_positive ha).ne' (by simpa using h')

end Asymptotics.SgedSlow
