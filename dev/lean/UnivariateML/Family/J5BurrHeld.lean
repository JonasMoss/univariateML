module

public import UnivariateML.Family.BurrHeld

import Mathlib.Tactic.ByContra
import Mathlib.Tactic.Push

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.BurrHeld

variable {n : ℕ}

private theorem bddAbove_of_max {α : Type*} {f : α → ℝ} {d : Set α}
    {p : α} (hp : IsMaxOn f d p) : BddAbove (f '' d) := by
  refine ⟨f p, ?_⟩
  rintro _ ⟨q, hq, rfl⟩
  exact hp hq

/-- Atlas Burr, shape1, criterion, failure and uniqueness. On the log-data
coordinates the nonconstant branch has one maximizer, and the constant
branch has unbounded likelihood. -/
theorem j5_first_classification (hn : 0 < n) {k : ℝ} (hk : 0 < k)
    (y : Fin n → ℝ) :
    ((∃ p ∈ firstDomain, IsMaxOn (firstLik y k) firstDomain p) ↔
      ∃ i j, y i ≠ y j) ∧
    ((∃ i j, y i ≠ y j) → ∃! p, p ∈ firstDomain ∧
      IsMaxOn (firstLik y k) firstDomain p) ∧
    ((∀ i j, y i = y j) → ¬ BddAbove (firstLik y k '' firstDomain)) := by
  have hconst (hc : ∀ i j, y i = y j) : ¬ BddAbove (firstLik y k '' firstDomain) := by
    let i : Fin n := ⟨0, hn⟩
    rw [show y = fun _ ↦ y i from funext fun j ↦ hc j i]
    exact first_constant_unbounded hn k (y i)
  refine ⟨⟨?_, ?_⟩, first_existsUnique hn hk, hconst⟩
  · rintro ⟨p, _, hp⟩
    by_contra! hc
    exact hconst hc (bddAbove_of_max hp)
  · intro hv
    obtain ⟨p, ⟨hp, hm⟩, _⟩ := first_existsUnique hn hk hv
    exact ⟨p, hp, hm⟩

/-- Atlas Burr, scale, failure and criterion. Negative log ratios represent
observations below the held scale. -/
theorem j5_scale_classification (hn : 0 < n) (z : Fin n → ℝ) :
    ((∃ p ∈ shapeDomain, IsMaxOn (scaleLik z) shapeDomain p) ↔
      (∃ i j, z i ≠ z j) ∧ (∃ i, z i < 0)) ∧
    (∀ c ≤ 0, (∀ i, z i = c) → ¬ BddAbove (scaleLik z '' shapeDomain)) ∧
    ((∀ i, 0 ≤ z i) → (∃ i, 0 < z i) →
      IsLUB (scaleLik z '' shapeDomain) (paretoValue z) ∧
        ∀ p ∈ shapeDomain, scaleLik z p < paretoValue z) := by
  have hconst (c : ℝ) (hc : c ≤ 0) (hz : ∀ i, z i = c) :
      ¬ BddAbove (scaleLik z '' shapeDomain) := by
    rw [show z = fun _ ↦ c from funext hz]
    exact scale_constant_unbounded hn hc
  refine ⟨⟨?_, ?_⟩, hconst, scale_pareto_supremum hn⟩
  · rintro ⟨p, hp, hm⟩
    have hneg : ∃ i, z i < 0 := by
      by_contra! hz
      by_cases hpos : ∃ i, 0 < z i
      · exact scale_pareto_no_max hn hz hpos ⟨p, hp, hm⟩
      · push Not at hpos
        exact hconst 0 le_rfl (fun i ↦ le_antisymm (hpos i) (hz i)) (bddAbove_of_max hm)
    refine ⟨?_, hneg⟩
    by_contra! hc
    obtain ⟨i, hi⟩ := hneg
    exact hconst (z i) hi.le (fun j ↦ hc j i) (bddAbove_of_max hm)
  · rintro ⟨hv, hnz⟩
    obtain ⟨p, ⟨hp, hm⟩, _⟩ := scale_existsUnique hn hv hnz
    exact ⟨p, hp, hm⟩

end UnivariateML.BurrHeld

end
