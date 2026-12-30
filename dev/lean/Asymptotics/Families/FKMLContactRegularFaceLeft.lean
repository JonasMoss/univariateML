module

public import Asymptotics.Families.FKMLContactRegularFaceTaylor
import all Asymptotics.Families.FKMLContactLeftVectorBound
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Directional control at the logarithmic end of a contact sample

Vary the lifted probability coordinates on a line in a common
analytic neighborhood. Only a logarithmic weight is needed here.

## Deviations
This bound concerns the perturbed sample, whose smallest probability
is bounded below. The actual minimum is compared separately.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace


theorem left_estimate (t : ℝ) :
    ∃ K > (0 : ℝ), ∃ r > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, p < r → ∀ x d : V,
    ‖x‖ * (1 + |log p|) < r → ‖x + d‖ * (1 + |log p|) < r →
      Estimate t p x d (K * (1 + |log p|) ^ 2) := by
  obtain ⟨F, hF, b, hb, hh⟩ := left_log t
  obtain ⟨K, hK, a, ha, hk⟩ := local_bounds hF
  let r := min a b / 2
  refine ⟨K, hK, r, by unfold r; positivity, fun p hp hr x d hx hy ↦ ?_⟩
  let L := 1 + |log p|
  let y := liftProb p d - liftProb p 0
  have he (c : ℝ) : liftProb p (x + c • d) = liftProb p x + c • y := by
    simp [y, liftProb, add_mul, mul_assoc]
  have hy' : liftProb p (x + d) = liftProb p x + y := by simpa using he 1
  have hs (z : V) (hz : ‖z‖ * L < r) : ‖liftProb p z‖ < min a b := by
    have h₀ : ‖liftProb p 0‖ = p := by
      simp [liftProb, Prod.norm_def, abs_of_pos hp.1, hp.1.le]
    apply (norm_le_norm_sub_add _ (liftProb p 0)).trans_lt
    rw [h₀]
    exact (add_le_add_left (lift_norm p z) p).trans_lt (by unfold r L at *; linarith)
  obtain ⟨hx₁, hx₂⟩ := lt_min_iff.mp (hs x hx)
  obtain ⟨hy₁, hy₂⟩ := lt_min_iff.mp (hs (x + d) hy)
  rw [hy'] at hy₁
  obtain ⟨hd, hb', _, ht⟩ := hk (liftProb p x) y hx₁.le hy₁.le
  have hc : Continuous (fun c : ℝ ↦ ‖liftProb p x + c • y‖) := by fun_prop
  have hpath : HasDerivAt (fun c : ℝ ↦ entry t p (x + c • d))
      (fderiv ℝ F (liftProb p x) y) 0 := by
    apply hd.congr_of_eventuallyEq
    filter_upwards [hc.continuousAt.eventually (gt_mem_nhds
      (by simpa using hx₂ : ‖liftProb p x + (0 : ℝ) • y‖ < b))] with c h
    rw [entry, hh _ hp _ (by rw [he]; exact h.le), he]
  have hnorm : ‖y‖ ≤ ‖d‖ * L := lift_norm p d
  rw [Estimate, rate, hpath.deriv]
  refine ⟨hpath, ?_, ?_⟩
  · rw [← Real.norm_eq_abs]
    have hL : 1 ≤ L := le_add_of_nonneg_right (abs_nonneg _)
    apply hb'.trans
    apply (mul_le_mul_of_nonneg_left hnorm hK.le).trans
    rw [mul_comm ‖d‖, ← mul_assoc]
    exact mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
      (le_self_pow₀ hL (by norm_num : (2 : ℕ) ≠ 0)) hK.le) (norm_nonneg _)
  rw [entry, entry, hh _ hp _ hy₂.le, hh _ hp _ hx₂.le, hy', ← Real.norm_eq_abs]
  exact ht.trans ((mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (norm_nonneg _) hnorm 2) hK.le).trans_eq (by unfold L; ring))

end RegularFace
end Asymptotics.FKMLContact
