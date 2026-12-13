module

public import UnivariateML.Family.BP2BinomialPeaks
import Mathlib.Data.Finset.Sort
import Mathlib.Topology.Order.IntermediateValue
import Mathlib.Tactic

set_option linter.style.header false

/-!
# At most four maximizing sizes for underdispersed binomial samples

The forward difference is nonpositive just after a maximizing size and
nonnegative just before the next one. Its continuous extension therefore
has a zero between them in the left-closed, right-open size interval.
This argument includes ties between adjacent integers.
-/

@[expose] public section

open Set

namespace UnivariateML.BP2

open BinomialSize (mean variance feasible profile)

noncomputable section

variable {n : ℕ} {x : Fin n → ℕ}

private theorem zero_between_winners (hn : 0 < n) (hv : mean x < maxCount x) {A B : ℕ}
    (hA : A ∈ maximizingSizes x) (hB : B ∈ maximizingSizes x) (hAB : A < B) :
    ∃ z ∈ Ico (A : ℝ) (B : ℝ), z ∈ transformZeros x := by
  have hm : maxCount x ≤ A := by
    have ha := hA.1
    rwa [feasible_eq] at ha
  have hab : (A : ℝ) ≤ ((B - 1 : ℕ) : ℝ) := by exact_mod_cast (show A ≤ B - 1 by omega)
  have ha : increment x A ≤ 0 := sub_nonpos.mpr (hA.2 (by
    rw [feasible_eq, mem_Ici]; omega : A + 1 ∈ feasible x))
  have hb : 0 ≤ increment x (B - 1) := by
    rw [increment, show B - 1 + 1 = B by omega]
    exact sub_nonneg.mpr (hB.2 (by rw [feasible_eq, mem_Ici]; omega : B - 1 ∈ feasible x))
  rw [increment_at_feasible hn hv hm] at ha
  rw [increment_at_feasible hn hv (show maxCount x ≤ B - 1 by omega)] at hb
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  have hA' : upper x - 1 < (A : ℝ) := by
    have h : (maxCount x : ℝ) ≤ A := by exact_mod_cast hm
    exact sub_lt_iff_lt_add.mpr (max_lt (by linarith) (by linarith))
  have hdom : Icc (A : ℝ) ((B - 1 : ℕ) : ℝ) ⊆ Ioi (upper x - 1) :=
    fun _ hy ↦ hA'.trans_le hy.1
  have hz : (0 : ℝ) ∈ transform x '' Icc (A : ℝ) ((B - 1 : ℕ) : ℝ) :=
    intermediate_value_Icc hab ((continuousOn_transform x).mono hdom)
      ⟨nonpos_of_mul_nonpos_right ha hn', nonneg_of_mul_nonneg_right hb hn'⟩
  obtain ⟨z, hz, he⟩ := hz
  have hlt : ((B - 1 : ℕ) : ℝ) < B := by exact_mod_cast (show B - 1 < B by omega)
  exact ⟨z, ⟨hz.1, hz.2.trans_lt hlt⟩, hdom hz, he⟩

/-- A bound of r distinct zeros permits at most r+1 global maximizing sizes. -/
theorem maximizing_sizes_le_of_zeros (hn : 0 < n) (hv : 0 < variance x) {r : ℕ}
    (hr : (transformZeros x).encard ≤ (r : ℕ∞)) :
    (maximizingSizes x).encard ≤ ((r + 1 : ℕ) : ℕ∞) := by
  by_contra! h
  have h' : ((r + 1 + 1 : ℕ) : ℕ∞) ≤ (maximizingSizes x).encard := by
    rw [Nat.cast_add, Nat.cast_one]
    exact (ENat.add_one_le_iff (by simp)).mpr h
  obtain ⟨T, hTS, hT⟩ := exists_subset_encard_eq h'
  have hf : T.Finite := finite_of_encard_eq_coe (k := r + 1 + 1) hT
  have hc : hf.toFinset.card = r + 1 + 1 :=
    ENat.natCast_inj.mp (hf.encard_eq_coe_toFinset_card.symm.trans hT)
  let q := hf.toFinset.orderEmbOfFin hc
  have hq (i) : q i ∈ maximizingSizes x :=
    hTS (hf.mem_toFinset.mp (Finset.orderEmbOfFin_mem _ _ i))
  have hcross (i : Fin (r+1)) :
      ∃ z ∈ Ico (q i.castSucc : ℝ) (q i.succ : ℝ), z ∈ transformZeros x :=
    zero_between_winners hn (mean_lt_maxCount x hn hv) (hq _) (hq _)
      (q.strictMono Fin.castSucc_lt_succ)
  choose z hz hzero using hcross
  have hmono : StrictMono z := by
    intro i j hij
    have hfin : i.succ ≤ j.castSucc := Nat.succ_le_of_lt hij
    exact (hz i).2.trans_le ((by exact_mod_cast q.monotone hfin :
      (q i.succ : ℝ) ≤ (q j.castSucc : ℝ)).trans (hz j).1)
  have hle := ((le_encard_iff_exists_fin_injective _ (r+1)).mpr
    ⟨z, hzero, hmono.injective⟩).trans hr
  exact Nat.not_succ_le_self r (ENat.natCast_le_natCast.mp hle)

/-- For a nonconstant underdispersed integer sample at most four sizes
maximize the fully profiled binomial likelihood. -/
theorem maximizing_sizes_le_four (x : Fin n → ℕ) (hn : 0 < n)
    (hv : 0 < variance x) (hu : variance x < mean x) :
    (maximizingSizes x).encard ≤ 4 := by
  simpa using maximizing_sizes_le_of_zeros (x := x) (r := 3) hn hv
    (by simpa using transform_zeros_le_three x hn hu)

end
end UnivariateML.BP2
