module

public import UnivariateML.Family.DiscreteWeibull
import Mathlib.Analysis.Calculus.ContDiff.Deriv
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.SpecialFunctions.ExpDeriv

set_option linter.style.header false

public section

open Set Filter Topology

namespace Asymptotics.DiscreteWeibull

abbrev Param := ℝ × ℝ

open UnivariateML.DiscreteWeibull

/-- This is a count law, not a two-sided continuous Weibull. The support
is fixed, and there is no location coordinate or location cusp. -/
theorem mass_pos_at {p : Param} (hp : p ∈ domain) (k : ℕ) : 0 < mass k p := by
  have hb : 0 < p.2 := hp.2
  cases k with
  | zero => simp [mass,survival,sub_pos,Real.exp_lt_one_iff,Real.exp_pos]
  | succ k =>
    simp only [mass,survival,Nat.succ_ne_zero,ite_false,sub_pos,Real.exp_lt_exp,neg_lt_neg_iff]
    unfold endpoint
    have hlog : Real.log (↑k.succ:ℝ) < Real.log (↑(k.succ+1):ℝ) :=
      Real.log_lt_log (by exact_mod_cast Nat.succ_pos k) (by exact_mod_cast Nat.lt_succ_self k.succ)
    linarith [mul_lt_mul_of_pos_left hlog hb]

theorem survival_contDiff (k : ℕ) : ContDiff ℝ 2 (survival k) := by
  by_cases hk : k=0
  · have he : survival k = fun _ : Param ↦ (1:ℝ) := by funext p; simp [survival,hk]
    rw [he]
    fun_prop
  · have he : survival k = fun p : Param ↦ Real.exp (-Real.exp (p.1+p.2*Real.log (k:ℝ))) := by
      funext p
      simp [survival,hk,endpoint]
    rw [he]
    fun_prop

theorem logMass_contDiffAt {p : Param} (hp : p ∈ domain) (k : ℕ) :
    ContDiffAt ℝ 2 (fun q ↦ Real.log (mass k q)) p := by
  have h := (survival_contDiff k).sub (survival_contDiff (k+1))
  exact h.contDiffAt.log (mass_pos_at hp k).ne'

/-- Two survival probabilities determine both free coefficients. This
gives a finite-cell route to global confinement, avoiding a continuum
of boundary escape paths. -/
theorem survival_one_two_identifiable {p q : Param}
    (h1 : survival 1 p = survival 1 q)
    (h2 : survival 2 p = survival 2 q) : p = q := by
  have h1' : p.1=q.1 := by
    simpa [survival,endpoint] using h1
  have h2' : p.1+p.2*Real.log 2=q.1+q.2*Real.log 2 := by
    simpa [survival,endpoint] using h2
  have hlog : 0 < Real.log 2 := Real.log_pos (by norm_num)
  have he : p.2=q.2 := by
    rw [h1'] at h2'
    exact (mul_left_inj' hlog.ne').mp (add_left_cancel h2')
  exact Prod.ext h1' he

/-- The first two cell masses already identify the parameter. -/
theorem first_two_cells_identifiable {p q : Param}
    (h0 : mass 0 p = mass 0 q) (h1 : mass 1 p = mass 1 q) : p=q := by
  have hs : survival 1 p = survival 1 q := by
    have h := h0
    simp only [mass,survival,ite_true] at h
    simpa [survival] using h
  apply survival_one_two_identifiable hs
  unfold mass at h1
  rw [hs] at h1
  linarith

end Asymptotics.DiscreteWeibull

end
