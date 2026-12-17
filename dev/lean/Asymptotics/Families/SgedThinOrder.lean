module

public import Asymptotics.Families.GedMoving
import TauCeti.Data.Fin.Tuple.OrderStatistic

set_option linter.style.header false

/-! # Reading a thinned race from the order statistics

The k-th nearest point to an endpoint has the radial rank of the
k-th occurrence of the corresponding sign, as soon as that occurrence
is in the sample. Sorting and padding with zeros gives a single sequence
space on which to take both limits.

## Deviations

Each sign is treated separately. The convergence is pathwise.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SgedThin
open BhattRace BhattDepth BhattSigns BhattExperiment

noncomputable def sorted (n : ℕ) (x : Fin n → ℝ) (i : ℕ) :=
  if h : i < n then (x ∘ Tuple.sort x) ⟨i,h⟩ else 0

theorem sorted_measurable (n : ℕ) : Measurable (sorted n) := by
  apply Measurable.of_eval
  intro i
  by_cases h : i < n
  · have he : (fun x ↦ sorted n x i) = TauCeti.orderStatistic (⟨i,h⟩ : Fin n) := by
      funext x
      rw [sorted, dite_eq_left h, TauCeti.orderStatistic_def]; rfl
    exact he.symm ▸ TauCeti.measurable_orderStatistic _
  · simp only [sorted, dite_eq_right h]
    exact measurable_const

theorem sorted_perm {n : ℕ} (σ : Equiv.Perm (Fin n)) (x : Fin n → ℝ) :
    sorted n (x ∘ σ) = sorted n x := by
  funext i
  simp only [sorted, Tuple.comp_perm_comp_sort_eq_comp_sort]

private theorem rank (n k : ℕ) (hk : k ≤ n) (s : ℕ → Bool) (b : Bool)
    {x : Fin n → ℝ} (p : ℝ → Prop) [DecidablePred p]
    (hp : ∀ j : Fin n, p (x j) ↔ j.val < k ∧ s j.val = b) :
    (Finset.univ.filter (fun i ↦ p ((x ∘ Tuple.sort x) i))).card = count s b k := by
  let f (j : ℕ) : ℕ := if j < k ∧ s j = b then 1 else 0
  calc
    _ = ∑ i, if p (x (Tuple.sort x i)) then (1 : ℕ) else 0 := by simp [Finset.sum_boole]
    _ = ∑ i, if p (x i) then (1 : ℕ) else 0 := Equiv.sum_comp (Tuple.sort x)
      (fun j ↦ if p (x j) then (1 : ℕ) else 0)
    _ = ∑ i : Fin n, f i.val := Finset.sum_congr rfl fun j _ ↦ by simp only [f, hp j]
    _ = ∑ i ∈ Finset.range k, f i := by
      rw [Fin.sum_univ_eq_sum_range]
      exact (Finset.sum_subset (Finset.range_subset_range.mpr hk)
        (fun j _ h ↦ by simp [f, Finset.mem_range.not.mp h])).symm
    _ = ∑ i ∈ Finset.range k, if s i = b then (1 : ℕ) else 0 := by
      exact Finset.sum_congr rfl fun j h ↦ by simp [f, Finset.mem_range.mp h]
    _ = _ := by simp [count, Nat.count_eq_card_filter_range, Finset.sum_boole]

theorem sorted_mark {w : Path} (hw : Good w) (b : Bool) (i n : ℕ)
    (hn : idx w.1 b i < n) :
    sorted n (fun j ↦ GedMoving.mark w b n j.val) i = depth n (idx w.1 b i) w.2 := by
  let k := idx w.1 b i
  let x (j : Fin n) := GedMoving.mark w b n j.val
  let a := depth n k w.2
  have hcount : count w.1 b k = i := Nat.count_nth_of_infinite (infinite hw.1 b) i
  have hi : i < n := (hcount ▸ Nat.count_le (fun j ↦ w.1 j = b) (n := k) :
    i ≤ k).trans_lt hn
  let j : Fin n := ⟨i,hi⟩
  have hl (m : Fin n) : x m < a ↔ m.val < k ∧ w.1 m.val = b := by
    unfold x GedMoving.mark a
    split
    · next h =>
      simp only [h, and_true]
      exact ⟨fun hm ↦ lt_of_not_ge fun hmk ↦ hm.not_ge (depth_mono hw.2 hmk m.isLt),
        fun hmk ↦ depth_strict hw.2 hmk hn⟩
    · next h =>
      simp only [h, and_false, iff_false]
      linarith only [depth_lt (x := w.2) m.isLt, depth_lt (x := w.2) (show k < n from hn)]
  have hu (m : Fin n) : x m ≤ a ↔ m.val < k+1 ∧ w.1 m.val = b := by
    unfold x GedMoving.mark a
    split
    · next h =>
      simp only [h, and_true, Nat.lt_succ_iff]
      exact ⟨fun hm ↦ le_of_not_gt fun hmk ↦ hm.not_gt (depth_strict hw.2 hmk m.isLt),
        fun hmk ↦ depth_mono hw.2 hmk hn⟩
    · next h =>
      simp only [h, and_false, iff_false]
      linarith only [depth_lt (x := w.2) m.isLt, depth_lt (x := w.2) (show k < n from hn)]
  rw [sorted, dite_eq_left hi]
  change (x ∘ Tuple.sort x) j = a
  apply le_antisymm
  · rw [← Tuple.lt_card_le_iff_apply_le_of_monotone (Tuple.monotone_sort x),
      rank n (k+1) hn w.1 b (x := x) (· ≤ a) hu]
    unfold count at hcount ⊢
    rw [Nat.count_succ, hcount, ite_eq_left (idx_sign hw.1 b i)]
    exact Nat.lt_succ_self _
  · apply le_of_not_gt
    rw [← Tuple.lt_card_lt_iff_apply_lt_of_monotone (Tuple.monotone_sort x),
      rank n k hn.le w.1 b (x := x) (· < a) hl, hcount]
    exact lt_irrefl _

noncomputable def thinned (b : Bool) (w : Path) (i : ℕ) :=
  arrival w.2 (idx w.1 b i)

theorem measurable_thinned (b : Bool) : Measurable (thinned b) := by
  apply Measurable.of_eval
  intro i
  have hm : Measurable (fun q : (ℕ → ℝ) × ℕ ↦ arrival q.1 q.2) :=
    measurable_from_prod_countable_left fun j ↦ by simp only [arrival]; fun_prop
  exact hm.comp (measurable_snd.prodMk ((idx_measurable b i).comp measurable_fst))

theorem marked_limit (b : Bool) {w : Path} (hw : Good w) :
    Tendsto (fun n ↦ sorted n (fun j ↦ GedMoving.mark w b n j.val)) atTop (𝓝 (thinned b w)) := by
  apply tendsto_pi_nhds.mpr
  intro i
  apply (depth_limit hw.2 (idx w.1 b i)).congr'
  filter_upwards [eventually_gt_atTop (idx w.1 b i)] with n hn
  exact (sorted_mark hw b i n hn).symm

end Asymptotics.SgedThin
