module

public import Mathlib.Algebra.BigOperators.Group.Finset.Basic
public import Mathlib.Basic.Real.Basic
public import Mathlib.Data.Fintype.Fin

set_option linter.style.header false

@[expose] public section

namespace UnivariateML.AE13Counts

/-- Zero multiplicities contribute no likelihood term. The natural
fixed-count level chart is indexed by the occupied levels. -/
theorem sum_occupied {n : ℕ} (w : Fin n → ℕ) (f : Fin n → ℝ) :
    (∑ i, (w i : ℝ) * f i) =
      ∑ i ∈ Finset.univ.filter (fun i ↦ 0 < w i), (w i : ℝ) * f i := by
  rw [Finset.sum_filter]
  apply Finset.sum_congr rfl
  intro i _
  by_cases h : 0 < w i
  · exact (ite_eq_left h).symm
  · simp [h, Nat.eq_zero_of_not_pos h]

end UnivariateML.AE13Counts

end
