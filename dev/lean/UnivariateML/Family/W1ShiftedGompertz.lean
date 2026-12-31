module

public import UnivariateML.Family.ShapeFacesShiftedGompertz
public import UnivariateML.Generic.W1Bounds
import Mathlib.Tactic

/-!
# Shifted Gompertz crossing endpoint

This is the lower endpoint comparison for the written narrow bracket.
`CX1ShiftedGompertz.narrow_crossing` adds the upper endpoint, the crossing
and the count of exactly two winners.
-/

@[expose] public section

namespace UnivariateML.W1ShiftedGompertz

open Real
open ShapeFacesShiftedGompertz

private theorem base_exp_upper : exp (-(39 / 40 : ℝ)) ≤ 3772 / 10000 := by
  have h := (W1Bounds.exp_mem_Icc
    (show -(39 / 40 : ℝ) ∈ Set.Icc (-(39 / 40)) (-(39 / 40)) from ⟨le_rfl, le_rfl⟩)
    (by norm_num) (by norm_num) (n := 12) (by decide)).2
  norm_num [Finset.sum_range_succ, Nat.factorial] at h
  linarith

private theorem outlier_exp_upper : exp (-(1677 / 200 : ℝ)) ≤ 1 / 4000 := by
  have h := (W1Bounds.exp_mem_Icc
    (show -(559 / 600 : ℝ) ∈ Set.Icc (-(559 / 600)) (-(559 / 600)) from ⟨le_rfl, le_rfl⟩)
    (by norm_num) (by norm_num) (n := 10) (by decide)).2
  norm_num [Finset.sum_range_succ, Nat.factorial] at h
  have hsmall : exp (-(559 / 600 : ℝ)) ≤ 397 / 1000 := by linarith
  have hpow := pow_le_pow_left₀ (exp_pos _).le hsmall 9
  rw [← exp_nat_mul] at hpow
  norm_num at hpow
  linarith

private theorem log_bounds :
    (53999 : ℝ) / 100000 ≤ log (429 / 250) ∧
    (62696 : ℝ) / 100000 ≤ log (23399 / 12500) ∧
    (87532 : ℝ) / 100000 ≤ log (47993 / 20000) := by
  have h₁ := (W1Bounds.log_mem_Icc (show (1 : ℝ) ≤ 429 / 250 by norm_num) 8).1
  have h₂ := (W1Bounds.log_mem_Icc (show (1 : ℝ) ≤ 23399 / 12500 by norm_num) 8).1
  have h₃ := (W1Bounds.log_mem_Icc (show (1 : ℝ) ≤ 47993 / 20000 by norm_num) 8).1
  norm_num [Finset.sum_range_succ] at h₁ h₂ h₃
  exact ⟨by linarith, by linarith, by linarith⟩

/-- At the lower endpoint of the narrow crossing bracket a feasible
positive-shape fit beats the entire exponential submodel. -/
theorem lower_endpoint :
    let x : Fin 10 → ℝ := fun i ↦ if i = 0 then 43 / 5 else 1
    ∀ b > 0, logLik x b 0 < logLik x (39 / 40) (7 / 5) := by
  intro x b hb
  obtain ⟨h₁, h₂, h₃⟩ := log_bounds
  let c : ℝ := 25 / 44
  have hc : 0 < c := by norm_num [c]
  have hface : logLik x b 0 ≤ 10 * log c - 10 := by
    have h := log_le_sub_one_of_pos (div_pos hb hc)
    rw [log_div hb.ne' hc.ne'] at h
    norm_num [logLik, x, Fin.sum_univ_succ]
    norm_num [c] at h
    linarith
  have hratio : log (39 / 40 : ℝ) - log c = log (429 / 250) := by
    rw [← log_div (by norm_num) hc.ne']
    norm_num [c]
  have hlo₂ : (62696 : ℝ) / 100000 ≤
      log (1 + 7 / 5 * (1 - exp (-(39 / 40)))) :=
    h₂.trans (log_le_log (by norm_num) (by linarith [base_exp_upper]))
  have hlo₃ : (87532 : ℝ) / 100000 ≤
      log (1 + 7 / 5 * (1 - exp (-(1677 / 200)))) :=
    h₃.trans (log_le_log (by norm_num) (by linarith [outlier_exp_upper]))
  apply hface.trans_lt
  norm_num [logLik, survivalSum, x, Fin.sum_univ_succ]
  linarith [base_exp_upper, outlier_exp_upper]

end UnivariateML.W1ShiftedGompertz

end
