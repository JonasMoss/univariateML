module

public import Asymptotics.Families.SgedScalarSplit
import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # Exact independence after splitting the uniform order statistics

The normalized upper tail divides two residual radii. Their common
exponential spacings cancel in the ratio. Only the clocks beyond the
split remain, independently of all order statistics up to the split.

## Deviations

The finite-sample independence is for the rescaled tail. The original
tail uses a random factor that tends to one at any fixed split rank.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedThin
open BhattRace BhattDepth Twopiece4ExponentialRace

private def fill (S : Finset ℕ) (y : S → ℝ) (i : ℕ) :=
  if h : i ∈ S then y ⟨i,h⟩ else 0

private theorem fill_measurable (S : Finset ℕ) : Measurable (fill S) := by
  apply Measurable.of_eval
  intro i
  by_cases h : i ∈ S
  · simp only [fill, dite_eq_left h]
    exact measurable_pi_apply _
  · simp only [fill, dite_eq_right h]
    exact measurable_const

noncomputable def initial (k n : ℕ) (x : ℕ → ℝ) (i : ℕ) :=
  if i ≤ k then (n : ℝ) * (1 - radius n i x) else 0

noncomputable def residual (k n : ℕ) (x : ℕ → ℝ) (i : ℕ) :=
  if i + k + 1 < n then
    (n : ℝ) * exp ((clock n k x - clock n (n - 1 - i) x) / n) else 0

private theorem initial_measurable (k n : ℕ) : Measurable (initial k n) := by
  apply Measurable.of_eval
  intro i
  by_cases h : i ≤ k <;> simp only [initial, h, ↓reduceIte, radius, clock] <;> fun_prop

private theorem residual_measurable (k n : ℕ) : Measurable (residual k n) := by
  apply Measurable.of_eval
  intro i
  by_cases h : i + k + 1 < n <;> simp only [residual, h, ↓reduceIte, clock] <;> fun_prop

variable {k n : ℕ}

private theorem blocks (k n : ℕ) : IndepFun (initial k n) (residual k n) stdExpSpace := by
  let A := Finset.range (k + 1)
  let B := Finset.Ico (k + 1) n
  have hd : Disjoint A B := Finset.disjoint_left.mpr fun _ ha hb ↦
    (Finset.mem_range.mp ha).not_ge (Finset.mem_Ico.mp hb).1
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hi : iIndepFun (fun i (x : ℕ → ℝ) ↦ x i) stdExpSpace := by
    rw [stdExpSpace_def]
    exact iIndepFun_infinitePi (X := fun _ ↦ id) (fun _ ↦ measurable_id)
  have he := (hi.indepFun_finset A B hd (fun j ↦ measurable_pi_apply j)).comp
    ((initial_measurable k n).comp (fill_measurable A))
    ((residual_measurable k n).comp (fill_measurable B))
  apply he.congr
  · refine ae_of_all _ fun x ↦ ?_
    funext i
    simp only [Function.comp_apply, initial]
    split
    · next h =>
      have hc : clock n i (fill A (fun j ↦ x j.val)) = clock n i x := by
        apply Finset.sum_congr rfl
        intro j hj
        have hj' : j ∈ A := Finset.mem_range.mpr
          ((Finset.mem_range.mp hj).trans_le (Nat.succ_le_succ h))
        rw [fill, dite_eq_left hj']
      rw [radius, radius, hc]
    · rfl
  · refine ae_of_all _ fun x ↦ ?_
    funext i
    simp only [Function.comp_apply, residual]
    split
    · next h =>
      have hc : ∀ y, clock n k y - clock n (n - 1 - i) y =
          -(∑ j ∈ Finset.Ico (k+1) (n - 1 - i + 1), (n : ℝ) * y j / (n - (j : ℝ))) := by
        intro y
        unfold clock
        rw [← Finset.sum_range_add_sum_Ico _ (show k+1 ≤ n - 1 - i + 1 by omega)]
        abel
      rw [hc, hc]
      have hm : ∀ j ∈ Finset.Ico (k+1) (n - 1 - i + 1),
          fill B (fun a ↦ x a.val) j = x j := by
        intro j hj
        obtain ⟨hj₁,hj₂⟩ := Finset.mem_Ico.mp hj
        rw [fill, dite_eq_left (show j ∈ B from Finset.mem_Ico.mpr ⟨hj₁,by omega⟩)]
      congr 4
      exact Finset.sum_congr rfl fun j hj ↦ by rw [hm j hj]
    · rfl

theorem unmarked_eq {x : ℕ → ℝ} (hx : x ∈ LeftEMGEdgeUnique.good) {i : ℕ} (hi : i < n) :
    unmarked n x i = n * (1 - radius n i x) := by
  have hm : Monotone (fun j : Fin n ↦ (n : ℝ) * (1 - radius n j.val x)) := by
    intro a b hab
    have hh := depth_mono hx hab b.isLt
    unfold depth at hh
    dsimp only
    linarith only [hh]
  have he : unmarked n x = sorted n (fun j ↦ n * (1 - radius n j.val x)) := by
    unfold unmarked scaled
    congr 1
    funext j
    rw [← clock_eq, radius]
  rw [he, sorted, dite_eq_left hi, Tuple.sort_eq_refl_iff_monotone.mpr hm]
  rfl

theorem split_indep (hk : k < n) :
    IndepFun (front k ∘ unmarked n) (back k n ∘ unmarked n) stdExpSpace := by
  have hx := LeftEMGEdgeUnique.good_ae LeftEMGEdgeWindow.gap_upper_ae
  apply (blocks k n).congr
  · filter_upwards [hx] with x h
    funext i
    simp only [Function.comp_apply, initial, front]
    split
    · next hi => exact (unmarked_eq h (hi.trans_lt hk)).symm
    · rfl
  · filter_upwards [hx] with x h
    funext i
    simp only [Function.comp_apply, residual, back]
    split
    · next hi =>
      have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr ((Nat.zero_le _).trans_lt hk)
      rw [unmarked_eq h hk, unmarked_eq h (show n - 1 - i < n by omega)]
      have he : (clock n k x - clock n (n - 1 - i) x) / n =
          -clock n (n - 1 - i) x / n - -clock n k x / n := by ring
      rw [he, exp_sub, radius, radius]
      rw [mul_div_cancel_left₀ _ hn.ne', sub_sub_cancel]
      ring
    · rfl

end Asymptotics.SgedThin
