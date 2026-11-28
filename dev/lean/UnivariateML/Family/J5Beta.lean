module

public import UnivariateML.Family.Beta

import Mathlib.Tactic.ByContra

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.Beta

/-- Atlas beta, all free, criterion. A nonempty interior sample attains
exactly when two observations differ. -/
theorem j5_exists_iff {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, x i ∈ Ioo (0 : ℝ) 1) :
    (∃ p ∈ domain, IsMaxOn (logLik x) domain p) ↔ ∃ i j, x i ≠ x j := by
  constructor
  · intro h
    by_contra! hconst
    let i : Fin n := ⟨0, hn⟩
    have heq : x = fun _ ↦ x i := funext fun j ↦ hconst j i
    rw [heq] at h
    exact constant_noMLE hn (hx i) h
  · intro h
    obtain ⟨p, ⟨hp, hm⟩, _⟩ := (jointMLE_iff hn hx).mpr h
    exact ⟨p, hp, hm⟩

end UnivariateML.Beta

end
