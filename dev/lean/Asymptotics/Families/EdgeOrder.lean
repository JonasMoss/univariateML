module

public import Asymptotics.Families.EdgeBound
import Mathlib.Data.Fin.Tuple.Sort

set_option linter.style.header false

/-!
# Prefix bounds from observation counts

A count strictly larger than the zero-based rank places the corresponding
order statistic below the threshold, even with ties. Taking a prefix of
the sorted data can only decrease the sum of any nonnegative penalty.

## Deviations

The count assumptions are deterministic. Only the first k entries of the
output sequence are used. Beyond the sample it is padded by zeros.
-/

public section

open Set

namespace Asymptotics.ThinEdge

private theorem count_eq {n : ℕ} (x : Fin n → ℝ) (z : ℝ) :
    (∑ j : Fin n, (Iic z).indicator (fun _ ↦ (1 : ℝ)) (x j)) =
      ((Finset.univ.filter (fun j ↦ x j ≤ z)).card : ℝ) := by
  simp [Set.indicator, Finset.sum_boole]

theorem min_bound {n : ℕ} (x : Fin n → ℝ) {z : ℝ}
    (hz : 0 < ∑ j : Fin n, (Iic z).indicator (fun _ ↦ (1 : ℝ)) (x j)) :
    ∃ j, x j ≤ z := by
  rw [count_eq, Nat.cast_pos, Finset.card_pos] at hz
  obtain ⟨j, hj⟩ := hz
  exact ⟨j, (Finset.mem_filter.mp hj).2⟩

theorem order_bound {n k : ℕ} (x : Fin n → ℝ) (z : ℕ → ℝ)
    (hz : ∀ i < k, (i : ℝ) < ∑ j : Fin n, (Iic (z i)).indicator (fun _ ↦ (1 : ℝ)) (x j)) :
    ∃ Y : ℕ → ℝ, (∀ i < k, Y i ≤ z i) ∧ ∀ f : ℝ → ℝ, (∀ t, 0 ≤ f t) →
      (∑ i ∈ Finset.range k, f (Y i)) ≤ ∑ j : Fin n, f (x j) := by
  let y := x ∘ Tuple.sort x
  have hsum (f : ℝ → ℝ) : (∑ i, f (y i)) = ∑ i, f (x i) :=
    Equiv.sum_comp (Tuple.sort x) (fun i ↦ f (x i))
  have hc (i : ℕ) (hi : i < k) :
      i < (Finset.univ.filter (fun j ↦ y j ≤ z i)).card := by
    have h := hz i hi
    rw [← hsum ((Iic (z i)).indicator (fun _ ↦ (1 : ℝ))), count_eq] at h
    exact_mod_cast h
  have hin (i : ℕ) (hi : i < k) : i < n :=
    (hc i hi).trans_le (by simpa using (Finset.card_filter_le
      (Finset.univ : Finset (Fin n)) (fun j ↦ y j ≤ z i)))
  have hkn : k ≤ n := le_of_not_gt fun h ↦ (hin n h).false
  let Y := fun i : ℕ ↦ if h : i < n then y ⟨i, h⟩ else 0
  refine ⟨Y, ?_, ?_⟩
  · intro i hi
    rw [show Y i = y ⟨i, hin i hi⟩ from dite_eq_left (hin i hi)]
    exact (Tuple.lt_card_le_iff_apply_le_of_monotone (j := ⟨i, hin i hi⟩)
      (Tuple.monotone_sort x)).mp (hc i hi)
  · intro f hf
    refine (Finset.sum_le_sum_of_subset_of_nonneg (Finset.range_mono hkn)
      (fun i _ _ ↦ hf (Y i))).trans_eq ?_
    rw [← Fin.sum_univ_eq_sum_range (fun i ↦ f (Y i)), ← hsum f]
    exact Finset.sum_congr rfl fun i _ ↦ by simp [Y]

end Asymptotics.ThinEdge
end
