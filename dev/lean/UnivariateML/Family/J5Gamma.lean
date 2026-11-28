module

public import UnivariateML.Family.Gamma

import Mathlib.Tactic.ByContra

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.Gamma

/-- Atlas gamma, all free, criterion. Positive data attain exactly when
two observations differ. -/
theorem j5_joint_exists_iff {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) :
    (∃ p ∈ domain, IsMaxOn (fun q ↦ logLik x q.1 q.2) domain p) ↔
      ∃ i j, x i ≠ x j := by
  constructor
  · intro h
    by_contra! he
    let i : Fin n := ⟨0, hn⟩
    rw [show x = fun _ ↦ x i from funext fun j ↦ he j i] at h
    exact constant_noMLE hn (hx i) h
  · intro h
    obtain ⟨p, ⟨hp, hm⟩, _⟩ := jointMLE hn hx h
    exact ⟨p, hp, hm⟩

end UnivariateML.Gamma

end
