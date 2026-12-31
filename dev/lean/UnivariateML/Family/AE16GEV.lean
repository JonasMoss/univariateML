module

public import UnivariateML.Family.EVGEV
public import UnivariateML.Family.AE3GEV

import Mathlib.Tactic

set_option linter.style.header false

/-! Right endpoint of the held-scale GEV crossing bracket.

## Deviations

The endpoint comparison supplies a strict win but does not locate the
exact transition. `CX1GEVHeld.held_scale_crossing` proves that it lies inside
(4, 100) and that a fit of shape above minus one ties with the reverse fit.
-/

@[expose] public section

namespace UnivariateML.AE16GEV

open Set Real

/-- At the upper end of the held-scale witness path, shape one and
location zero beat every feasible reverse-exponential fit at scale one. -/
theorem held_scale_right_endpoint :
    let x : Fin 4 → ℝ := ![0,100,100,100]
    (1,0,1) ∈ EVGEV.domain x ∧
      ∀ m : ℝ, (-1,m,1) ∈ EVGEV.domain x →
        GEV.logLik x (-1) (m,1) < GEV.logLik x 1 (0,1) := by
  dsimp only
  constructor
  · refine ⟨by norm_num [Set.mem_Icc], by norm_num, ?_⟩
    intro i
    fin_cases i <;> norm_num [GEV.supportArg]
  · intro m hm
    have hSupport : if (-1 : ℝ) = -1 then 0 ≤ GEV.supportArg (-1) 100 (m,1)
        else 0 < GEV.supportArg (-1) 100 (m,1) := hm.2.2 (1 : Fin 4)
    have hM : 99 ≤ m := by
      norm_num [GEV.supportArg] at hSupport
      linarith
    have hLog : log (101 : ℝ) < 5 := by
      apply (log_lt_iff_lt_exp (by norm_num)).2
      apply lt_of_lt_of_le _ (sum_le_exp_of_nonneg (by norm_num : (0:ℝ) ≤ 5) 7)
      norm_num [Finset.sum_range_succ]
    rw [← AE3GEV.reverseLikelihood_eq_gev]
    simp only [AE3GEV.reverseLikelihood, GEV.logLik, GEV.supportArg,
      Fin.sum_univ_four]
    norm_num [Real.rpow_neg_one]
    linarith

end UnivariateML.AE16GEV

end
