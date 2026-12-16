module

public import Mathlib.Analysis.Normed.Module.FiniteDimension
import Asymptotics.Vendor.KolmogorovChentsov

set_option linter.style.header false

/-!
# Polynomial nets in finite-dimensional normed spaces

Every subset of a fixed ball has a net whose centers lie in that subset.
The threshold for a polynomial cardinality bound can be chosen uniformly
over all such subsets.

## Deviations

The exponent includes one extra power of the sample size to absorb a
constant depending on the radius and the dimension.
-/

public section

open Set Metric Filter
open scoped ENNReal NNReal

namespace Asymptotics

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E]
  {p : E} {R : ℝ}

private theorem internal_net (hR : 0 < R) {δ : ℝ} (hδ : 0 < δ)
    {S : Set E} (hS : S ⊆ ball p R) :
    ∃ t : Finset E, (t : Set E) ⊆ S ∧
      (t.card : ℝ) ≤ (4 * R / δ + 1) ^ Module.finrank ℝ E ∧
      ∀ q ∈ S, ∃ z ∈ t, ‖q - z‖ ≤ δ := by
  let r : ℝ≥0 := ⟨R, hR.le⟩
  let ε : ℝ≥0 := ⟨δ, hδ.le⟩
  have he : ε / 2 ≠ 0 := by
    have : 0 < ε := hδ
    positivity
  have hs : S ⊆ closedEBall p r := by
    rw [closedEBall_coe]
    exact hS.trans ball_subset_closedBall
  have ha := (ENat.toENNReal_le.mpr (coveringNumber_subset_le (ε := ε) hs)).trans
    (coveringNumber_closedEBall_le (ε / 2) p r)
  have hb : (2 * (r : ℝ≥0∞) / ↑(ε / 2) + 1) ^ Module.finrank ℝ E ≠ ∞ := by
    finiteness
  have hc : coveringNumber ε S ≠ ⊤ := by
    intro h
    rw [h, ENat.toENNReal_top] at ha
    exact hb (top_unique ha)
  obtain ⟨C, hC, hfin, hcov, hcard⟩ := exists_set_encard_eq_coveringNumber hc
  refine ⟨hfin.toFinset, by simpa using hC, ?_, ?_⟩
  · rw [← hcard, hfin.encard_eq_coe_toFinset_card, ENat.toENNReal_coe] at ha
    have h := ENNReal.toReal_mono hb ha
    rw [ENNReal.toReal_natCast, ENNReal.toReal_pow, ENNReal.toReal_add (by finiteness)
      (by finiteness), ENNReal.toReal_div, ENNReal.toReal_mul, ENNReal.toReal_ofNat,
      ENNReal.coe_toReal, ENNReal.coe_toReal, NNReal.coe_div, NNReal.coe_ofNat,
      ENNReal.toReal_one] at h
    convert h using 2
    change 4 * R / δ + 1 = 2 * R / (δ / 2) + 1
    ring
  · intro q hq
    obtain ⟨z, hz⟩ := mem_iUnion.mp (hcov.subset_iUnion_closedBall hq)
    obtain ⟨hzC, hdist⟩ := mem_iUnion.mp hz
    refine ⟨z, hfin.mem_toFinset.mpr hzC, ?_⟩
    rw [← dist_eq_norm]
    exact mem_closedBall.mp hdist

/-- A net of mesh `n⁻ᵏ` and polynomial size, uniformly over subsets of a bounded ball. -/
theorem polynomial_net (hR : 0 < R) (k : ℕ) :
    ∃ d : ℕ, ∀ᶠ n : ℕ in atTop, ∀ S : Set E, S ⊆ ball p R →
      ∃ t : Finset E, (t : Set E) ⊆ S ∧ t.card ≤ n ^ d ∧
        ∀ q ∈ S, ∃ z ∈ t, ‖q - z‖ ≤ ((n : ℝ) ^ k)⁻¹ := by
  let D := Module.finrank ℝ E
  refine ⟨k * D + 1, ?_⟩
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop ((4 * R + 1) ^ D)),
    eventually_ge_atTop 1] with n hn hn1
  have hn' : 1 ≤ (n : ℝ) := by exact_mod_cast hn1
  have hn0 : 0 < (n : ℝ) := zero_lt_one.trans_le hn'
  intro S hS
  obtain ⟨t, ht, hc, hcov⟩ := internal_net hR (show 0 < ((n : ℝ) ^ k)⁻¹ by positivity) hS
  refine ⟨t, ht, ?_, hcov⟩
  have h : (t.card : ℝ) ≤ (n : ℝ) ^ (k * D + 1) := calc
    _ ≤ (4 * R * (n : ℝ) ^ k + 1) ^ D := by simpa only [div_inv_eq_mul] using hc
    _ ≤ (((n : ℝ) ^ k) * (4 * R + 1)) ^ D := by
      gcongr
      linarith only [one_le_pow₀ hn' (n := k)]
    _ = (n : ℝ) ^ (k * D) * (4 * R + 1) ^ D := by rw [mul_pow, pow_mul]
    _ ≤ _ := by rw [pow_succ]; gcongr
  exact_mod_cast h

end Asymptotics

end
