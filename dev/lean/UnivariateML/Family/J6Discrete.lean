module

public import UnivariateML.Family.Discrete2

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.YuleSimon

/-- Atlas yulesimon / all free / criterion. A finite maximizer exists exactly
when some observation exceeds one. -/
theorem j6_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℕ} (hx : ∀ i, 0 < x i) :
    (∃ r ∈ Ioi 0, IsMaxOn (logLik x) (Ioi 0) r) ↔ ∃ i, 1 < x i := by
  refine ⟨?_, fun h ↦ ((existsUnique_mle_iff hn hx).mpr h).exists⟩
  intro hm
  by_contra h
  have he (i : Fin n) : x i = 1 := by
    have hp := hx i
    have hu := not_exists.mp h i
    omega
  exact (allOnes_boundary hn he).2.2 hm

end UnivariateML.YuleSimon

namespace UnivariateML.Zeta

/-- Atlas zeta / all free / criterion. A finite maximizer of the untruncated
likelihood exists exactly when some observation exceeds one. -/
theorem j6_criterion {n : ℕ} (hn : 0 < n) {x : Fin n → ℕ} (hx : ∀ i, 0 < x i) :
    (∃ s ∈ Ioi 1, IsMaxOn (logLik x) (Ioi 1) s) ↔ ∃ i, 1 < x i := by
  constructor
  · intro hm
    by_contra h
    have he (i : Fin n) : x i = 1 := by
      have hp := hx i
      have hu := not_exists.mp h i
      omega
    exact (allOnes_boundary he).2.2 hm
  · rintro ⟨i, hi⟩
    apply ExistsUnique.exists ((existsUnique_mle_iff hn hx).mpr ?_)
    unfold empiricalMeanLog
    apply div_pos _ (by exact_mod_cast hn)
    exact Finset.sum_pos' (fun j _ ↦ Real.log_nonneg (by exact_mod_cast hx j))
      ⟨i, Finset.mem_univ _, Real.log_pos (by exact_mod_cast hi)⟩

end UnivariateML.Zeta

end
