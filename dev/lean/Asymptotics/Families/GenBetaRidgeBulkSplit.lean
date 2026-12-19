module

public import Asymptotics.Families.GenBetaRidgeContest

set_option linter.style.header false

/-! # Joint comparison with the bulk coordinate

The independent block comparison also applies after intersecting the
grid event with a bound on the bulk score. Both Gaussian comparisons
use the same standard normal factor after projecting off the bulk.

## Deviations

The block layout and grid size must satisfy the same constraints as
in the scan comparison.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open LindebergReplace
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem bulk_split (s : IIDSample P (expMeasure 1)) (A : ℝ) :
    ∃ err : ℕ → ℝ, Tendsto err atTop (𝓝 0) ∧
    ∀ᶠ n : ℕ in atTop, ∀ {S J : Type} [Fintype S] [Fintype J]
      (t : J → ℝ) {m : ℕ} (c : Fin m → ℝ),
      (Fintype.card (S × Fin m × J) : ℝ) ≤ A * log n * sqrt (log n) →
      (∀ i j, exp (t j + c i) ∈ powers n) →
      (∀ i k, i ≠ k → ∀ j l, 60 * radius n ≤ |(t j + c i) - (t l + c k)|) →
      ∀ σ : S → ℝ, (∀ j, |σ j| = 1) → ∀ b : S × Fin m × J → ℝ, ∀ z : ℝ,
      let p := P.real {w | (∀ j, σ j.1 *
        scan (fun i : Fin n ↦ s.obs i w) (blockPower S t c j) ≤ b j) ∧
        bulk (fun i : Fin n ↦ s.obs i w) ≤ z}
      (copies S t m).real {x | ∀ j, σ j.1 * x j ≤ b j - 2 * padding n} *
        normalCDF (z - padding n) - err n ≤ p ∧
        p ≤ (copies S t m).real {x | ∀ j, σ j.1 * x j ≤ b j + 2 * padding n} *
          normalCDF (z + padding n) + err n := by
  obtain ⟨e, he, h⟩ := bulk_grid s A
  obtain ⟨K, hK, hk⟩ := spaced_second
  obtain ⟨D, hD, hd⟩ := gaussian_comparison.{0}
  refine ⟨fun n ↦ e n + compareError D K A n, by
    simpa using he.add (compareError_zero D K A), ?_⟩
  filter_upwards [h, hk, radius_atTop.eventually (eventually_gt_atTop 0),
    (tendsto_log_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))).eventually
      (eventually_gt_atTop 0)] with n hn hkn hr hl
  intro S J _ _ t m c hcard hv hsep σ hs b z p
  change 0 < log n at hl
  have hp : 0 < padding n := by unfold padding; positivity
  have hcost : (D / padding n) ^ 2 * (Fintype.card (S × Fin m × J) : ℝ) ^ 2 *
      (K / (log n) ^ 5) ≤ compareError D K A n := by
    have ha := (Nat.cast_nonneg _).trans hcard
    unfold compareError
    apply le_add_of_le_of_nonneg _ (by positivity)
    exact mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hcard _) (by positivity))
      (by positivity)
  have h₁ := hn hcard (blockPower S t c) (fun j ↦ hv j.2.1 j.2.2)
    (fun j ↦ σ j.1) (fun j ↦ hs j.1) b z
  have h₂ := hd (grid_mean (blockPower S t c)) (copies_mean (S := S) t m) (hkn t c hsep)
    (fun j ↦ σ j.1) (fun j ↦ hs j.1)
  have hu := (h₂ (fun j ↦ b j + padding n) _ hp).2
  have hl' := (h₂ (fun j ↦ b j - padding n) _ hp).1
  simp only [← sub_add_eq_sub_sub, add_assoc, ← two_mul] at hl' hu
  dsimp only [p]
  have hn (y : ℝ) : normalCDF y ∈ Icc (0 : ℝ) 1 :=
    ⟨measureReal_nonneg, (measureReal_mono (subset_univ _)).trans_eq probReal_univ⟩
  have hp₁ := mul_le_mul_of_nonneg_right hl' (hn (z - padding n)).1
  have hp₂ := mul_le_mul_of_nonneg_right hu (hn (z + padding n)).1
  have cost (y : ℝ) : (D / padding n) ^ 2 * (Fintype.card (S × Fin m × J) : ℝ) ^ 2 *
      (K / (log n) ^ 5) * normalCDF y ≤ compareError D K A n :=
    (mul_le_of_le_one_right (by positivity) (hn y).2).trans hcost
  constructor
  · linarith only [h₁.1, hp₁, cost (z - padding n)]
  · linarith only [h₁.2, hp₂, cost (z + padding n)]

end
end Asymptotics.GenBetaRidge
end
