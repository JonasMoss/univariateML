module

public import Mathlib.Topology.Algebra.Polynomial
public import Mathlib.Topology.Order.IntermediateValue
public import Mathlib.Basic.Real.Basic
import Mathlib.Algebra.Polynomial.Roots
import Mathlib.Data.Finset.Max
import Mathlib.Topology.Instances.Real.Lemmas
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Distinct roots between negative poles

Suppose a polynomial evaluated at each of a finite collection of points has
the sign of the product of the differences from all the other points.
Those signs alternate. This gives a root in each gap even if the polynomial
arose by clearing denominators of a function undefined at the points.
-/

@[expose] public section

namespace UnivariateML.PoleRoots

open Polynomial

private theorem between_poles (s : Finset ℝ) (P : ℝ[X])
    (hp : ∀ a ∈ s, 0 < P.eval a * ∏ b ∈ s.erase a, (a - b))
    {a b : ℝ} (ha : a ∈ s) (hb : b ∈ s) (hab : a < b)
    (hnext : ∀ c ∈ s, a < c → b ≤ c) :
    ∃ r ∈ Set.Ioo a b, P.eval r = 0 := by
  -- Each common factor has the same sign at both endpoints.
  have hprod : 0 < ∏ c ∈ (s.erase b).erase a, (a - c) * (b - c) := by
    apply Finset.prod_pos
    intro c hc
    obtain ⟨hca, hc⟩ := Finset.mem_erase.mp hc
    obtain ⟨hcb, hc⟩ := Finset.mem_erase.mp hc
    rcases hca.lt_or_gt with h | h
    · exact mul_pos (sub_pos.mpr h) (sub_pos.mpr (h.trans hab))
    · exact mul_pos_of_neg_of_neg (sub_neg.mpr h)
        (sub_neg.mpr ((hnext c hc h).lt_of_ne hcb.symm))
  have hneg : (∏ c ∈ s.erase a, (a - c)) * (∏ c ∈ s.erase b, (b - c)) < 0 := by
    rw [← Finset.mul_prod_erase _ _ (Finset.mem_erase.mpr ⟨hab.ne', hb⟩ :
          b ∈ s.erase a),
        ← Finset.mul_prod_erase _ _ (Finset.mem_erase.mpr ⟨hab.ne, ha⟩ :
          a ∈ s.erase b),
        mul_mul_mul_comm, Finset.erase_right_comm, ← Finset.prod_mul_distrib]
    exact mul_neg_of_neg_of_pos (mul_neg_of_neg_of_pos (sub_neg.mpr hab) (sub_pos.mpr hab)) hprod
  have hs := mul_pos (hp a ha) (hp b hb)
  rw [mul_mul_mul_comm] at hs
  have hopp : P.eval a * P.eval b < 0 := by
    by_contra! h
    exact hs.not_ge (mul_nonpos_of_nonneg_of_nonpos h hneg.le)
  rcases mul_neg_iff.mp hopp with h | h
  · exact intermediate_value_Ioo' hab.le P.continuousOn ⟨h.2, h.1⟩
  · exact intermediate_value_Ioo hab.le P.continuousOn h

/-- A polynomial with the indicated signs at the negative poles has at least
one distinct negative root for each pair of successive poles. -/
theorem negative_roots (s : Finset ℝ) (hs : s.Nonempty) (hneg : ∀ a ∈ s, a < 0)
    (P : ℝ[X]) (hp : ∀ a ∈ s, 0 < P.eval a * ∏ b ∈ s.erase a, (a - b)) :
    P ≠ 0 ∧ ∃ t : Finset ℝ, s.card ≤ t.card + 1 ∧ ∀ a ∈ t, a < 0 ∧ P.eval a = 0 := by
  have hP : P ≠ 0 := by
    rintro rfl
    obtain ⟨a, ha⟩ := hs
    simpa using hp a ha
  refine ⟨hP, P.roots.toFinset.filter (· < 0), ?_, ?_⟩
  · apply Finset.card_le_of_interleaved
    intro a ha b hb hab hadj
    have hnext (c : ℝ) (hc : c ∈ s) (hac : a < c) : b ≤ c :=
      le_of_not_gt fun hcb ↦ hadj c hc ⟨hac, hcb⟩
    obtain ⟨r, hr, he⟩ := between_poles s P hp ha hb hab hnext
    exact ⟨r, Finset.mem_filter.mpr
      ⟨Multiset.mem_toFinset.mpr ((mem_roots hP).mpr he), hr.2.trans (hneg b hb)⟩, hr⟩
  · intro r hr
    obtain ⟨h, hr⟩ := Finset.mem_filter.mp hr
    exact ⟨hr, (mem_roots hP).mp (Multiset.mem_toFinset.mp h)⟩

end UnivariateML.PoleRoots
