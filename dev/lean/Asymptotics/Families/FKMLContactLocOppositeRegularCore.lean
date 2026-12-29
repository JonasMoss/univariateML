module

public import Asymptotics.Families.FKMLContactLocOppositeRegularScore
public import Asymptotics.Families.FKMLRegularTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stability of the FKML quadratic residual under a contact shift

Issue #142. On a compact interval, the original and shifted observations
admit expansions with the same quadratic term.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

private theorem common_taylor {q : Chart} {p : ℝ} {B r : ℝ}
    (hs : 0 < q.1.2) (hp : p ∈ Ioo (0:ℝ) 1) (J : Curvature) (hb : 0 ≤ B)
    (ha : ∀ v ∈ Metric.closedBall (0 : ScoreSpace) r,
      AnalyticAt ℝ (jointLog q) (v,p) ∧ ‖jointHessian q (v,p)-J‖ ≤ B)
    {h : ScoreSpace} (hh : ‖h‖ ≤ r) :
    |residual q h p - ⟪J h,h⟫/2| ≤ ‖h‖^2 * B := by
  have hd (v : ScoreSpace) (hv : v ∈ Metric.closedBall (0 : ScoreSpace) r) :
      HasFDerivWithinAt (fun x ↦ jointGradient q (x,p)-J x) (jointHessian q (v,p)-J)
        (Metric.closedBall (0 : ScoreSpace) r) v :=
    ((partial_gradient (ha v hv).1).sub J.hasFDerivAt).hasFDerivWithinAt
  refine residual_segment hs hp J hb (fun v hv ↦ (ha v (by simpa using hv.trans hh)).1) ?_
  intro v hv
  have h0 := Metric.mem_closedBall_self (le_trans (norm_nonneg h) hh) (x:=(0:ScoreSpace))
  have hv' : v ∈ Metric.closedBall (0 : ScoreSpace) r := by simpa using hv.trans hh
  simpa [sub_right_comm] using Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le hd
    (fun x hx ↦ (ha x hx).2) (convex_closedBall _ _) h0 hv'

theorem core_shift (t : ℝ) {d ε : ℝ} (hd : 0 < d) (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ p ∈ core d, ∀ u : ℝ, |p-u| ≤ δ → ∀ x : ScoreSpace, ‖x‖ ≤ δ →
      |residual (trueParam 1 t) x u - residual (trueParam 1 t) x p|
        ≤ ε*‖x‖^2 := by
  let q := trueParam 1 t
  let K := core (d/2)
  have hs : 0 < q.1.2 := by norm_num [q,trueParam]
  have hk : IsCompact K := isCompact_Icc
  have hi : K ⊆ Ioo (0:ℝ) 1 := fun p hp ↦
    ⟨(half_pos hd).trans_le hp.1,hp.2.trans_lt (sub_lt_self _ (half_pos hd))⟩
  have he : 0 < ε/4 := by positivity
  obtain ⟨r,hr,ha⟩ := central_radius hs hk hi he
  have hc : ContinuousOn (fun p ↦ jointHessian q (0,p)) K := by
    intro p hp
    exact ((analytic_hessian (jointLog_analytic hs (hi hp))).continuousAt.comp
      (x := p) (f := fun u : ℝ ↦ ((0 : ScoreSpace),u))
      (continuousAt_const.prodMk continuousAt_id)).continuousWithinAt
  obtain ⟨b,hb,hclose⟩ := Metric.uniformContinuousOn_iff.mp
    (hk.uniformContinuousOn_of_continuous hc) _ he
  refine ⟨min (d/2) (min (b/2) r),by positivity,?_⟩
  intro p hp u hu x hx
  obtain ⟨hd',hb',_⟩ := show |p-u| ≤ d/2 ∧ |p-u| ≤ b/2 ∧ |p-u| ≤ r by
    simpa only [le_min_iff] using hu
  have hp' : p ∈ K := ⟨by linarith [hp.1],by linarith [hp.2]⟩
  have hu' : u ∈ K := ⟨by linarith [hp.1,(abs_le.mp hd').2],
    by linarith [hp.2,(abs_le.mp hd').1]⟩
  have hh : ‖x‖ ≤ r := by
    exact ((le_min_iff.mp (le_min_iff.mp hx).2).2)
  have H (z : ℝ) (hz : z ∈ K) (h : dist z p < b) :
      |residual q x z - ⟪jointHessian q (0,p) x,x⟫/2|
        ≤ ‖x‖^2 * (ε/2) := by
    have hJ := hclose z hz p hp' h
    rw [dist_eq_norm] at hJ
    have H := common_taylor hs (hi hz) (jointHessian q (0,p)) (half_pos hε).le (r:=r)
    refine H (fun v hv ↦ ⟨(ha z hz v hv).1,?_⟩) hh
    apply (norm_sub_le_norm_sub_add_norm_sub _ (jointHessian q (0,z)) _).trans
    linarith only [hJ,(ha z hz v hv).2]
  have h₁ := H u hu' (by rw [dist_comm,Real.dist_eq]; linarith)
  have h₂ := H p hp' (by simpa using hb)
  change |residual q x u - residual q x p| ≤ _
  refine (abs_sub_le _ (⟪jointHessian q (0,p) x,x⟫/2) _).trans ?_
  rw [abs_sub_comm _ (residual q x p)]
  linarith only [h₁,h₂]

theorem regular_core_shift (t : ℝ) {d ε : ℝ} (hd : 0 < d) (hε : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ p ∈ core d, ∀ u : ℝ, |p-u| ≤ δ → ∀ x : ℝ, |x| ≤ δ →
      |residual (trueParam 1 t) (x • slowAxis) u - residual (trueParam 1 t) (x • slowAxis) p|
        ≤ ε*x^2 := by
  obtain ⟨δ,hδ,h⟩ := core_shift t hd hε
  refine ⟨δ,hδ,?_⟩
  intro p hp u hu x hx
  simpa [norm_smul,norm_slowAxis] using
    h p hp u hu (x • slowAxis) (by simpa [norm_smul,norm_slowAxis] using hx)

end Asymptotics.FKMLContact
