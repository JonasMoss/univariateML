module

public import Asymptotics.Families.FKMLContactLeftVectorBound
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform local Taylor bounds in a regular contact chart

Near zero an analytic map has bounded derivative and a common
quadratic remainder about any two points in a smaller ball.

## Deviations
This deterministic estimate is used for the log density near the
contact and for the physical coordinate change away from it.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector RealInnerProductSpace
namespace RegularFace


variable {E G : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
  [NormedAddCommGroup G] [NormedSpace ℝ G] [CompleteSpace G]

theorem local_bounds {F : E → G} (hf : AnalyticAt ℝ F 0) :
    ∃ K > (0 : ℝ), ∃ r > (0 : ℝ), ∀ x y : E, ‖x‖ ≤ r → ‖x + y‖ ≤ r →
      HasDerivAt (fun c : ℝ ↦ F (x + c • y)) (fderiv ℝ F x y) 0 ∧
      ‖fderiv ℝ F x y‖ ≤ K * ‖y‖ ∧
      ‖F (x + y) - F x‖ ≤ K * ‖y‖ ∧
      ‖F (x + y) - F x - fderiv ℝ F x y‖ ≤ K * ‖y‖ ^ 2 := by
  obtain ⟨K, U, hU, hK⟩ := (hf.fderiv.contDiffAt (n := 1)).exists_lipschitzOnWith
  let L := ‖fderiv ℝ F 0‖ + K + 1
  have ht : ‖fderiv ℝ F 0‖ < L := by unfold L; linarith [K.coe_nonneg]
  have hsmall := hf.fderiv.continuousAt.norm.eventually (gt_mem_nhds ht)
  obtain ⟨r, hr, hh⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (inter_mem ((isOpen_analyticAt ℝ F).mem_nhds hf) (inter_mem hU hsmall))
  refine ⟨L, (norm_nonneg _).trans_lt ht, r, hr, fun x y hx hy ↦ ?_⟩
  let S := Metric.closedBall (0 : E) r
  have ha : x ∈ S := by simpa [S] using hx
  have hb : x + y ∈ S := by simpa [S] using hy
  have hc : Convex ℝ S := convex_closedBall _ _
  have hd (z) (hz : z ∈ S) : DifferentiableAt ℝ F z := (hh hz).1.differentiableAt
  have he (z) (hz : z ∈ S) : ‖fderiv ℝ F z‖ ≤ L := (hh hz).2.2.le
  have hl : HasDerivAt (fun c : ℝ ↦ x + c • y) y 0 := by
    simpa using ((hasDerivAt_id' (0 : ℝ)).smul_const y).const_add x
  refine ⟨(hd x ha).hasFDerivAt.comp_hasDerivAt_of_eq 0 hl (by simp),
    (ContinuousLinearMap.le_opNorm _ _).trans
      (mul_le_mul_of_nonneg_right (he _ ha) (norm_nonneg _)), ?_, ?_⟩
  · simpa using hc.norm_image_sub_le_of_norm_fderiv_le hd he ha hb
  let T := S ∩ Metric.closedBall x ‖y‖
  have ha' : x ∈ T := ⟨ha, Metric.mem_closedBall_self (norm_nonneg _)⟩
  have hb' : x + y ∈ T := ⟨hb, by simp [Metric.mem_closedBall, dist_eq_norm]⟩
  have hu (z) (hz : z ∈ T) : ‖fderiv ℝ F z - fderiv ℝ F x‖ ≤ L * ‖y‖ := by
    apply (hK.norm_sub_le (hh hz.1).2.1 (hh ha).2.1).trans
    have hn : ‖z - x‖ ≤ ‖y‖ := by rw [← dist_eq_norm]; exact hz.2
    exact mul_le_mul (by unfold L; linarith [norm_nonneg (fderiv ℝ F 0)]) hn
      (norm_nonneg _) ((norm_nonneg _).trans ht.le)
  have hv : Convex ℝ T := hc.inter (convex_closedBall _ _)
  simpa [pow_two, mul_assoc] using hv.norm_image_sub_le_of_norm_fderiv_le'
    (fun z (hz : z ∈ T) ↦ hd z hz.1) hu ha' hb'


def entry (t u : ℝ) (x : V) := logAt (trueParam 1 t) u (step x)

def rate (t u : ℝ) (x d : V) := deriv (fun r : ℝ ↦ entry t u (x + r • d)) 0

def Estimate (t u : ℝ) (x d : V) (K : ℝ) :=
  HasDerivAt (fun r : ℝ ↦ entry t u (x + r • d)) (rate t u x d) 0 ∧
  |rate t u x d| ≤ K * ‖d‖ ∧
  |entry t u (x + d) - entry t u x - rate t u x d| ≤ K * ‖d‖ ^ 2

theorem Estimate.mono {t u : ℝ} {x d : V} {K L : ℝ} (h : Estimate t u x d K)
    (hl : K ≤ L) : Estimate t u x d L :=
  ⟨h.1, h.2.1.trans (mul_le_mul_of_nonneg_right hl (norm_nonneg _)),
    h.2.2.trans (mul_le_mul_of_nonneg_right hl (sq_nonneg _))⟩

end RegularFace
end Asymptotics.FKMLContact
