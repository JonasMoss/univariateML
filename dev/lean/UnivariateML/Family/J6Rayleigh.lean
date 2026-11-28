module

public import UnivariateML.Family.ClosedForm

import Mathlib.Tactic

set_option linter.style.header false

/-!
## Deviations

This describes the exact likelihood and excludes a positive-likelihood fit.
The C++ rejection branch has no Lean model.
-/

@[expose] public section

open Set

namespace UnivariateML.Rayleigh

/-- Atlas rayleigh / all free / failure (mathematical clause). A zero
observation makes every feasible scale a zero-likelihood maximizer. -/
theorem j6_zero_failure {n : ℕ} {x : Fin n → ℝ} (hx : ∃ i, x i = 0) :
    (∀ s ∈ Ioi 0, likelihood x s = 0 ∧ IsMaxOn (likelihood x) (Ioi 0) s) ∧
    ¬ ∃ s ∈ Ioi 0, 0 < likelihood x s := by
  refine ⟨fun s hs ↦ ⟨likelihood_zero hx s, ((zero_ties hx s).mpr hs).2⟩, ?_⟩
  rintro ⟨s, _, hp⟩
  exact hp.ne' (likelihood_zero hx s)

end UnivariateML.Rayleigh

end
