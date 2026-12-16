module

public import Mathlib.Analysis.Calculus.LocalExtr.Rolle
public import Mathlib.Data.Finset.Max

set_option linter.style.header false

/-! # Counting distinct points supplied by Rolle's theorem -/

public section

namespace UnivariateML.RolleCount

open Finset

/-- Between consecutive points of a finite level set, Rolle's theorem gives
distinct zeros of the derivative, disjoint from the original points. Each
zero has an original point strictly to its left. -/
theorem between (s : Finset ℝ) (f : ℝ → ℝ)
    (hc : ∀ x ∈ s, ∀ y ∈ s, x < y → ContinuousOn f (Set.Icc x y))
    (he : ∀ x ∈ s, ∀ y ∈ s, f x = f y) :
    ∃ t : Finset ℝ, s.card ≤ t.card + 1 ∧ Disjoint s t ∧
      ∀ z ∈ t, (∃ x ∈ s, x < z) ∧ deriv f z = 0 := by
  induction s using Finset.induction_on_min with
  | empty => exact ⟨∅, by simp⟩
  | insert a s ha ih =>
    rcases s.eq_empty_or_nonempty with rfl | hs
    · exact ⟨∅, by simp⟩
    have sub : s ⊆ insert a s := subset_insert _ _
    obtain ⟨t, hcard, hdis, ht⟩ := ih
      (fun x hx y hy ↦ hc x (sub hx) y (sub hy))
      (fun x hx y hy ↦ he x (sub hx) y (sub hy))
    have hm := s.min'_mem hs
    obtain ⟨z, hz, hd⟩ := exists_deriv_eq_zero (ha _ hm)
      (hc a (mem_insert_self _ _) _ (sub hm) (ha _ hm))
      (he a (mem_insert_self _ _) _ (sub hm))
    have below (x : ℝ) (hx : x ∈ s) : z < x := hz.2.trans_le (s.min'_le x hx)
    have left (y : ℝ) (hy : y ∈ t) : z < y := by
      obtain ⟨x, hx, hxy⟩ := (ht y hy).1
      exact (below x hx).trans hxy
    refine ⟨insert z t, ?_, ?_, ?_⟩
    · rw [card_insert_of_notMem (fun h ↦ (ha a h).false),
        card_insert_of_notMem (fun h ↦ (left z h).false)]
      exact Nat.succ_le_succ hcard
    · refine disjoint_insert_left.mpr ⟨?_, disjoint_insert_right.mpr
        ⟨fun h ↦ (below z h).false, hdis⟩⟩
      exact fun h ↦ (mem_insert.mp h).elim hz.1.ne (fun h' ↦ hz.1.not_ge (left a h').le)
    · intro y hy
      rcases mem_insert.mp hy with rfl | h
      · exact ⟨⟨a, mem_insert_self _ _, hz.1⟩, hd⟩
      exact ⟨⟨a, mem_insert_self _ _, hz.1.trans (left y h)⟩, (ht y h).2⟩

end UnivariateML.RolleCount
