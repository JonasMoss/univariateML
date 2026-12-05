module

public import Asymptotics.Families.BNBinomOrdered

set_option linter.style.header false

public section

open Real

namespace Asymptotics.BNBinomSingularChart

/-- The label-invariant squared contrast, not the signed label difference,
enters each adjacent mass ratio linearly. -/
theorem step_chart (m a d : ℝ) (j : ℕ) :
    BNBinomOrdered.step (m-d,a,m+d) j =
      ((m+j)^2-d^2)/(a+2*m+j) := by
  unfold BNBinomOrdered.step
  congr 1 <;> ring

/-- Exact feasible chart for the ordered positive labels. The boundary
contrast zero is a one-sided face and its inverse is a square root. -/
theorem chart_domain (m a t : ℝ) (ht : 0 ≤ t) :
    (m-sqrt t,a,m+sqrt t) ∈ BNBinomOrdered.domain ↔
      0 < a ∧ 0 < m ∧ t < m^2 := by
  have hs := Real.sqrt_nonneg t
  have hsq := Real.sq_sqrt ht
  change (0 < m-sqrt t ∧ 0 < a ∧ m-sqrt t ≤ m+sqrt t) ↔ _
  constructor
  · rintro ⟨hm,ha,_⟩
    have hm' : sqrt t < m := by linarith
    refine ⟨ha,hs.trans_lt hm',?_⟩
    nlinarith [mul_pos (sub_pos.mpr hm') (show 0 < m+sqrt t by linarith)]
  · rintro ⟨ha,hm,hlt⟩
    have hh : sqrt t < m := by
      by_contra! h
      nlinarith [mul_nonneg (sub_nonneg.mpr h) (show 0 ≤ sqrt t+m by positivity)]
    exact ⟨sub_pos.mpr hh,ha,by linarith⟩

theorem step_squared_chart (m a t : ℝ) (ht : 0 ≤ t) (j : ℕ) :
    BNBinomOrdered.step (m-sqrt t,a,m+sqrt t) j =
      ((m+j)^2-t)/(a+2*m+j) := by
  rw [step_chart, Real.sq_sqrt ht]

end Asymptotics.BNBinomSingularChart
end
