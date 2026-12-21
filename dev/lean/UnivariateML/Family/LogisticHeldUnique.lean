module

public import UnivariateML.Family.LogisticHeld
public import UnivariateML.Family.LogLogisticHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global uniqueness for conditional logistic certificates

## Deviations
The positive precision-score sign excludes the unbounded case. The
uniqueness statements cover the full feasible parameter interval,
independently of the location of any proposed rounding cell.
-/

@[expose] public section

namespace UnivariateML

open Real Set LocationScale LocScaleInstances HeldSweepLocScale

variable {n : ℕ}

private theorem spread_ne {x : Fin n → ℝ} {c k : ℝ} (hk : 0 < k)
    (ht : 0 < Logistic.spread x c k) : ∃ i, x i ≠ c := by
  by_contra! he
  apply ht.not_ge
  apply Finset.sum_nonpos
  intro i _
  rw [he i, sub_self, zero_mul, zero_sub]
  exact neg_nonpos.mpr (inv_pos.mpr hk).le

namespace Logistic.Held

private theorem inverse_eq (x : Fin n → ℝ) (c s : ℝ) :
    logLik logisticLoss x (c, s) =
      inverseLogLik logisticLoss x (s⁻¹, c * s⁻¹) + 0 := by
  rw [add_zero]
  simp only [logLik, inverseLogLik, log_inv, div_eq_mul_inv, sub_mul, mul_comm s⁻¹]

/-- At any positive held scale, the logistic center is uniquely determined. -/
theorem center_unique {x : Fin n → ℝ} {s : ℝ} (hn : 0 < n) (hs : 0 < s) :
    ∃! c, IsMaxOn (fun t ↦ logLik logisticLoss x (t, s)) univ c := by
  have h : BijOn (fun c ↦ c * s⁻¹) univ univ := by
    refine ⟨fun _ _ ↦ mem_univ _, fun _ _ _ _ h ↦ mul_right_cancel₀ (inv_pos.mpr hs).ne' h, ?_⟩
    intro a _
    exact ⟨a * s, mem_univ _, mul_inv_cancel_right₀ hs.ne' _⟩
  have u := (Transfer.existsUnique_max_iff (f := fun t ↦ logLik logisticLoss x (t, s))
    (g := fun a ↦ inverseLogLik logisticLoss x (s⁻¹, a)) (c := 0)
    h (fun t _ ↦ inverse_eq x t s)).mpr (logistic_held_scale hn x (inv_pos.mpr hs))
  simpa only [mem_univ, true_and] using u

/-- A positive spread score at reciprocal scale also implies a unique free scale. -/
theorem precision_unique {x : Fin n → ℝ} {c l : ℝ} (hn : 0 < n) (hl : 0 < l)
    (ht : 0 < spread x c l⁻¹) :
    ∃! s, s ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun t ↦ logLik logisticLoss x (c, t)) (Ioi 0) s := by
  have h : BijOn (fun s : ℝ ↦ s⁻¹) (Ioi 0) (Ioi 0) :=
    ⟨fun _ hs ↦ inv_pos.mpr hs, fun _ _ _ _ he ↦ inv_injective he,
      fun s hs ↦ ⟨s⁻¹, inv_pos.mpr hs, inv_inv s⟩⟩
  exact (Transfer.existsUnique_max_iff (g := fun k ↦ inverseLogLik logisticLoss x (k, c * k))
    (c := 0) h (fun t _ ↦ inverse_eq x c t)).mpr
    ((logistic_held_location hn x c).mpr (spread_ne (inv_pos.mpr hl) ht))

end Logistic.Held

namespace LogLogistic.Held

/-- A positive spread score on the log sample implies a unique free shape. -/
theorem precision_unique {x : Fin n → ℝ} {a u : ℝ} (hn : 0 < n)
    (hx : ∀ i, 0 < x i) (ha : 0 < a) (hu : 0 < u)
    (ht : 0 < Logistic.spread (fun i ↦ log (x i)) (log a) u) :
    ∃! k, k ∈ Ioi (0 : ℝ) ∧ IsMaxOn (fun t ↦ logLik x (t, a)) (Ioi 0) k := by
  obtain ⟨i, hi⟩ := spread_ne hu ht
  exact heldScale_unique hn hx ha ⟨i, fun he ↦ hi (congrArg log he)⟩

end LogLogistic.Held

end UnivariateML
