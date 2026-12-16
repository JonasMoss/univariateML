module

public import Asymptotics.Families.EdgeJoint
public import Mathlib.Topology.UnitInterval

set_option linter.style.header false

/-! # Reading the first arrival from hinge sums

Subtracting a sum of positive parts from the running threshold gives
the threshold itself until the first arrival, then a value bounded
above by that arrival. The maximum reads off the capped first arrival
and varies at most by the uniform distance between the paths.

## Deviations

The extractor returns the cap if the sample is empty or all arrivals
exceed the cap. It does not recover arrival times beyond that window.
-/

@[expose] public section

open Set

namespace Asymptotics.ThinEdge

noncomputable def firstRead (B : ℝ) (z : C(unitInterval, ℝ)) : ℝ :=
  ⨆ t : unitInterval, B * (t : ℝ) - z t

theorem firstRead_le (B : ℝ) (z : C(unitInterval, ℝ)) (t : unitInterval) :
    B * (t : ℝ) - z t ≤ firstRead B z := by
  have hc : Continuous (fun u : unitInterval ↦ B * (u : ℝ) - z u) :=
    (continuous_const.mul continuous_subtype_val).sub z.continuous
  exact le_ciSup (isCompact_range hc).bddAbove t

theorem firstRead_lipschitz (B : ℝ) : LipschitzWith 1 (firstRead B) := by
  have bound (z w : C(unitInterval, ℝ)) : firstRead B z ≤ firstRead B w + dist z w := by
    apply ciSup_le
    intro t
    have h := ContinuousMap.dist_apply_le_dist (f := z) (g := w) t
    rw [Real.dist_eq] at h
    linarith only [firstRead_le B w t, (abs_le.mp h).1]
  apply lipschitzWith_iff_dist_le_mul.mpr
  intro z w
  rw [Real.dist_eq, NNReal.coe_one, one_mul]
  have h := bound w z
  rw [dist_comm] at h
  exact abs_le.mpr ⟨by linarith only [h], by linarith only [bound z w]⟩

theorem firstRead_cont (B : ℝ) : Continuous (firstRead B) :=
  (firstRead_lipschitz B).continuous

theorem firstRead_spec {B : ℝ} (hB : 0 < B) {n : ℕ} {x : Fin n → ℝ}
    (hx : ∀ i, 0 ≤ x i) {z : C(unitInterval, ℝ)}
    (hz : ∀ t : unitInterval, z t = ∑ i, max (B * (t : ℝ) - x i) 0) :
    IsLeast (insert B (range x)) (firstRead B z) := by
  obtain ⟨m, hm⟩ := ((finite_range x).insert B).isCompact.exists_isLeast
    (show (insert B (range x)).Nonempty from ⟨B, mem_insert _ _⟩)
  have hm0 : 0 ≤ m := by
    rcases hm.1 with rfl | ⟨i, rfl⟩
    · exact hB.le
    · exact hx i
  have hmB : m ≤ B := hm.2 (mem_insert _ _)
  have hmx (i : Fin n) : m ≤ x i := hm.2 (mem_insert_of_mem _ (mem_range_self i))
  have he : firstRead B z = m := by
    apply le_antisymm
    · apply ciSup_le
      intro t
      rw [hz]
      have hn (i : Fin n) : 0 ≤ max (B * (t : ℝ) - x i) 0 := le_max_right _ _
      rcases hm.1 with rfl | ⟨i, rfl⟩
      · exact (sub_le_self _ (Finset.sum_nonneg fun i _ ↦ hn i)).trans
          (mul_le_of_le_one_right hB.le t.2.2)
      · exact sub_le_comm.mp ((le_max_left _ _).trans
          (Finset.single_le_sum (fun j _ ↦ hn j) (Finset.mem_univ i)))
    · let t : unitInterval := ⟨m / B, div_nonneg hm0 hB.le, (div_le_one hB).mpr hmB⟩
      have ht : B * (t : ℝ) = m := mul_div_cancel₀ _ hB.ne'
      have h := firstRead_le B z t
      rw [hz, ht, Finset.sum_eq_zero (fun i _ ↦ max_eq_right (sub_nonpos.mpr (hmx i))),
        sub_zero] at h
      exact h
  exact he.symm ▸ hm

end Asymptotics.ThinEdge

end
