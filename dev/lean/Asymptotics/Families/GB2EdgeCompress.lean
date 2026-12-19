module

public import Asymptotics.Families.GB2EdgeMove

set_option linter.style.header false

/-! # Compressing finitely many arrival spacings

Shortening a finite prefix preserves the strong law and can only
decrease the distances from the first mark. As the compressed prefix
grows, every fixed mark approaches the first mark in centered units.

## Deviations

The spacing bound applies to the first n spacings only. The remaining
spacings are unchanged. All statements are deterministic.
-/

@[expose] public section
open Filter Topology
namespace Asymptotics.GB2Edge
open OrderedArrivals
noncomputable section

def Compressed (x y : Path) (n : ℕ) :=
  (∀ i, 0 < y i ∧ y i ≤ x i) ∧
  (∀ i < n, y i < 1 / ((n : ℝ) + 1) ^ 2) ∧ (∀ i, n ≤ i → y i = x i)

theorem Compressed.arrival {x y : Path} {n : ℕ} (hc : Compressed x y n)
    (hx : Arrival (marks x)) : Arrival (marks y) := by
  refine ⟨?_, times_pos (fun i ↦ (hc.1 i).1) 0, ?_⟩
  · apply strictMono_nat_of_lt_succ
    intro i
    unfold marks times
    rw [Finset.sum_range_succ y (i+1)]
    exact lt_add_of_pos_right _ (hc.1 _).1
  · let c := (∑ j ∈ Finset.range n, y j) - ∑ j ∈ Finset.range n, x j
    have hc0 : Tendsto (fun i : ℕ ↦ c / i) atTop (𝓝 0) :=
      tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
    have ht := hx.growth.add hc0
    rw [add_zero] at ht
    apply ht.congr'
    filter_upwards [eventually_ge_atTop n] with i hi
    have he : ∑ j ∈ Finset.Ico n (i+1), y j = ∑ j ∈ Finset.Ico n (i+1), x j :=
      Finset.sum_congr rfl fun j hj ↦ hc.2.2 j (Finset.mem_Ico.mp hj).1
    unfold marks times c
    rw [← add_div, ← Finset.sum_range_add_sum_Ico x (hi.trans (Nat.le_succ i)),
      ← Finset.sum_range_add_sum_Ico y (hi.trans (Nat.le_succ i)), he]
    ring

private theorem centered_mark (x : Path) (i : ℕ) :
    marks x i - marks x 0 = ∑ j ∈ Finset.range i, x (j+1) := by
  unfold marks times
  rw [Finset.sum_range_succ' _ i, Finset.sum_range_one, add_sub_cancel_right]

theorem Compressed.le_gap {x y : Path} {n : ℕ} (hc : Compressed x y n) (i : ℕ) :
    marks y i - marks y 0 ≤ marks x i - marks x 0 := by
  rw [centered_mark, centered_mark]
  exact Finset.sum_le_sum fun j _ ↦ (hc.1 (j+1)).2

theorem compressed_limit {x : Path} {y : ℕ → Path} (hc : ∀ n, Compressed x (y n) n) (i : ℕ) :
    Tendsto (fun n ↦ marks (y n) i - marks (y n) 0) atTop (𝓝 0) := by
  have ht : Tendsto (fun n : ℕ ↦ 1 / ((n : ℝ) + 1) ^ 2) atTop (𝓝 0) := by
    have h := ((tendsto_natCast_atTop_atTop (R := ℝ)).comp (tendsto_add_atTop_nat 1))
    simpa [Function.comp_def, one_div, inv_pow] using h.inv_tendsto_atTop.pow 2
  simp only [centered_mark]
  rw [← Finset.sum_const_zero (s := Finset.range i) (M := ℝ)]
  apply tendsto_finsetSum
  intro j _
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun n ↦ ((hc n).1 (j+1)).1.le) ?_
  filter_upwards [eventually_gt_atTop (j+1)] with n hn
  exact ((hc n).2.1 (j+1) hn).le

end
end Asymptotics.GB2Edge
end
