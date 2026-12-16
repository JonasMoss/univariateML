module

public import UnivariateML.Family.LomaxTwoPoint
public import Mathlib.Logic.Equiv.Fin.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Extending a Lomax sample by one new level

Repeat the original sample `N` times and add a block of the same length as
the original sample, constant at `t`. This realizes the mixing proportion
`1 / (N + 1)` by ordinary integer frequencies.
-/

@[expose] public section

namespace UnivariateML.LomaxExpand

open Lomax LomaxTwoPoint Real

noncomputable section

/-- A constant block at `t` followed by `N` copies of `x`. -/
def grow {n : ℕ} (N : ℕ) (x : Fin n → ℝ) (t : ℝ) : Fin ((N + 1) * n) → ℝ :=
  fun i ↦
    let j : Fin (N + 1) × Fin n := finProdFinEquiv.symm i
    if j.1 = 0 then t else x j.2

private theorem grow_pair {n N : ℕ} (x : Fin n → ℝ) (t : ℝ) (i : Fin (N + 1)) (j : Fin n) :
    grow N x t (finProdFinEquiv (i, j)) = if i = 0 then t else x j := by
  simp [grow]

/-- The average of any function on the expanded sample is a two-way mixture. -/
theorem avg_grow {n : ℕ} (hn : 0 < n) (N : ℕ) (x : Fin n → ℝ) (t : ℝ) (f : ℝ → ℝ) :
    avg (fun i ↦ f (grow N x t i)) =
      (1 - ((N : ℝ) + 1)⁻¹) * avg (fun i ↦ f (x i)) + ((N : ℝ) + 1)⁻¹ * f t := by
  have hsum : ∑ i, f (grow N x t i) = n * f t + N * ∑ j, f (x j) := by
    rw [← (finProdFinEquiv (m := N + 1) (n := n)).sum_comp
      (fun i ↦ f (grow N x t i)), Fintype.sum_prod_type, Fin.sum_univ_succ]
    simp [grow_pair, nsmul_eq_mul]
  unfold avg
  rw [hsum, Nat.cast_mul, Nat.cast_add, Nat.cast_one]
  have h : 0 < (n : ℝ) := by exact_mod_cast hn
  field_simp
  ring

theorem grow_pos {n N : ℕ} {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) {t : ℝ} (ht : 0 < t) :
    ∀ i, 0 < grow N x t i := by
  intro i
  simp only [grow]
  split
  · exact ht
  · exact hx _

/-- Adding a new smallest observation occupies exactly one new level. -/
theorem grow_card {n N : ℕ} (hn : 0 < n) (hN : 0 < N) {x : Fin n → ℝ} {t : ℝ}
    (ht : ∀ i, t < x i) :
    (Finset.univ.image (grow N x t)).card = (Finset.univ.image x).card + 1 := by
  have hset : Finset.univ.image (grow N x t) = insert t (Finset.univ.image x) := by
    ext a
    simp only [Finset.mem_image, Finset.mem_insert, Finset.mem_univ, true_and]
    constructor
    · rintro ⟨i, rfl⟩
      simp only [grow]
      split
      · exact Or.inl rfl
      · exact Or.inr ⟨_, rfl⟩
    · rintro (rfl | ⟨i, rfl⟩)
      · exact ⟨finProdFinEquiv ((0 : Fin (N + 1)), (⟨0, hn⟩ : Fin n)), by simp [grow_pair]⟩
      · exact ⟨finProdFinEquiv ((⟨0, hN⟩ : Fin N).succ, i), by simp [grow_pair]⟩
  rw [hset, Finset.card_insert_of_notMem]
  rintro h
  obtain ⟨i, _, hi⟩ := Finset.mem_image.mp h
  exact (ht i).ne hi.symm

end

end UnivariateML.LomaxExpand
