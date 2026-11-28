module

public import UnivariateML.Family.Triangular

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set

namespace UnivariateML.Triangular

/-- Atlas triang / a+b / uniqueness. Compatible samples either give a
zero-likelihood tie over the whole mode interval, or the observation knots
with the greatest likelihood are precisely the maximizing modes. -/
theorem j6_heldEndpoints_maximizers {n : ℕ} {a b : ℝ} {x : Fin n → ℝ}
    (hab : a < b) (hn : 0 < n) (hx : ∀ i, x i ∈ Icc a b) :
    let both := (∃ i, x i = a) ∧ (∃ i, x i = b)
    (both → ∀ c ∈ Icc a b, likelihood a b x c = 0 ∧
      IsMaxOn (likelihood a b x) (Icc a b) c) ∧
    (¬ both → ∀ c ∈ Icc a b, IsMaxOn (likelihood a b x) (Icc a b) c ↔
      0 < likelihood a b x c ∧ (∃ i, x i = c) ∧
        ∀ i, likelihood a b x (x i) ≤ likelihood a b x c) := by
  dsimp only
  constructor
  · intro h c _
    have hz := likelihood_zero_of_both_endpoints hab h.1 h.2
    refine ⟨hz c, ?_⟩
    intro d _
    change likelihood a b x d ≤ likelihood a b x c
    rw [hz d, hz c]
  · intro h c hc
    have he := isMaxOn_iff_observation hab hn hx h hc
    refine ⟨fun hm ↦ ⟨?_, he.mp hm⟩, fun hm ↦ he.mpr hm.2⟩
    by_cases ha : ∃ i, x i = a
    · have hpos := (likelihood_pos_iff hab hx (left_mem_Icc.mpr hab.le)).mpr
        ⟨fun _ _ ↦ rfl, fun i hi ↦ (h ⟨ha, i, hi⟩).elim⟩
      exact hpos.trans_le (hm (left_mem_Icc.mpr hab.le))
    · have hpos := (likelihood_pos_iff hab hx (right_mem_Icc.mpr hab.le)).mpr
        ⟨fun i hi ↦ (ha ⟨i, hi⟩).elim, fun _ _ ↦ rfl⟩
      exact hpos.trans_le (hm (right_mem_Icc.mpr hab.le))

end UnivariateML.Triangular

end
