module

public import UnivariateML.Family.LocScaleInstances
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Logistic scores in location and precision

## Deviations
The scores use precision k = 1/σ. The location derivative is k times
the location score. The precision derivative is minus the spread score.
This result concerns the exact global maximizer on the open domain.
-/

@[expose] public section

namespace UnivariateML.Logistic

open Set Real LocationScale LocScaleInstances

noncomputable section

variable {n : ℕ}

def psi (t : ℝ) := 1 - 2 / (1 + exp t)

def loc (x : Fin n → ℝ) (c k : ℝ) := ∑ i, psi (k * (x i - c))

def spread (x : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, ((x i - c) * psi (k * (x i - c)) - k⁻¹)

theorem psi_strict : StrictMono psi := by
  intro x y h
  exact sub_lt_sub_left (div_lt_div_of_pos_left (by norm_num : (0 : ℝ) < 2)
    (by positivity : 0 < 1 + exp x) (add_lt_add_right (exp_lt_exp.mpr h) _)) _

theorem psi_continuous : Continuous psi := by
  unfold psi
  exact continuous_const.sub (continuous_const.div
    (continuous_const.add continuous_exp) (fun t ↦ by positivity))

private def objective (x : Fin n → ℝ) (c k : ℝ) :=
  ∑ i, (log k - logisticLoss (k * (x i - c)))

private theorem objective_eq (x : Fin n → ℝ) (c k : ℝ) :
    objective x c k = logLik logisticLoss x (c, k⁻¹) := by
  simp [objective, logLik, log_inv, mul_comm k]

private theorem loc_deriv (x : Fin n → ℝ) (c k : ℝ) :
    HasDerivAt (fun t ↦ objective x t k) (k * loc x c k) c := by
  unfold loc objective
  rw [Finset.mul_sum]
  apply HasDerivAt.fun_sum
  intro i _
  have h := ((logistic_deriv (k * (x i - c))).comp c
    (((hasDerivAt_id c).const_sub (x i)).const_mul k)).const_sub (log k)
  simpa [Function.comp_def, psi, mul_comm] using h

private theorem precision_deriv (x : Fin n → ℝ) (c : ℝ) {k : ℝ} (hk : 0 < k) :
    HasDerivAt (objective x c) (-spread x c k) k := by
  unfold spread objective
  rw [← Finset.sum_neg_distrib]
  apply HasDerivAt.fun_sum
  intro i _
  have h := (hasDerivAt_log hk.ne').sub ((logistic_deriv (k * (x i - c))).comp k
    ((hasDerivAt_id k).mul_const (x i - c)))
  simpa [Function.comp_def, psi, mul_comm, Pi.sub_def] using h

/-- At a global maximizer in public coordinates both precision scores vanish. -/
theorem scores {x : Fin n → ℝ} {p : ℝ × ℝ}
    (hp : p ∈ domain ∧ IsMaxOn (logLik logisticLoss x) domain p) :
    loc x p.1 p.2⁻¹ = 0 ∧ spread x p.1 p.2⁻¹ = 0 := by
  have hk : 0 < p.2⁻¹ := inv_pos.mpr hp.1.2
  have hc : IsMaxOn (fun t ↦ objective x t p.2⁻¹) univ p.1 := by
    intro t _
    simp only [objective_eq, inv_inv, Prod.mk.eta]
    exact hp.2 (show (t, p.2) ∈ domain from ⟨mem_univ _, hp.1.2⟩)
  have hs : IsMaxOn (objective x p.1) (Ioi 0) p.2⁻¹ := by
    intro t ht
    simp only [objective_eq, inv_inv, Prod.mk.eta]
    exact hp.2 (show (p.1, t⁻¹) ∈ domain from ⟨mem_univ _, inv_pos.mpr ht⟩)
  have h₁ := (hc.isLocalMax Filter.univ_mem).hasDerivAt_eq_zero (loc_deriv x _ _)
  have h₂ := (hs.isLocalMax (Ioi_mem_nhds hk)).hasDerivAt_eq_zero (precision_deriv x _ hk)
  exact ⟨(mul_eq_zero.mp h₁).resolve_left hk.ne', neg_eq_zero.mp h₂⟩

end

end UnivariateML.Logistic
