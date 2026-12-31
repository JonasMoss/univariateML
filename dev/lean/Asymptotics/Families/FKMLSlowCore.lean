module

public import Asymptotics.Families.FKMLSlowInfo
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Approximating slow-shape information on compact probability intervals

## Deviations
Issues #114 and #142. The left shape belongs to [-1, 1]. The full Hessian is integrated
only on compact subintervals. The limit uses the right-shape entry alone.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLRegular

variable {q : Chart}

private theorem slow_center_projection (hs : 0 < q.1.2) {t : ℝ} (ht : 0 < t) :
    ⟪centerMean q (core t) slowAxis, slowAxis⟫ =
      ∫ p, (core t).indicator
        (fun u ↦ ⟪jointHessian q (0, u) slowAxis, slowAxis⟫) p ∂unitLaw := by
  have hc : ContinuousOn (fun p ↦ jointHessian q (0, p)) (core t) := by
    intro p hp
    have h : p ∈ Ioo (0 : ℝ) 1 := ⟨ht.trans_le hp.1, hp.2.trans_lt (sub_lt_self _ ht)⟩
    exact ((analytic_hessian (jointLog_analytic hs h)).continuousAt.comp
      (x := p) (f := fun u : ℝ ↦ ((0 : ScoreSpace), u))
      (continuousAt_const.prodMk continuousAt_id)).continuousWithinAt
  have hv : Integrable ((core t).indicator (fun p ↦ jointHessian q (0, p))) volume :=
    (hc.integrableOn_compact isCompact_Icc).integrable_indicator measurableSet_Icc
  let L : Curvature →L[ℝ] ℝ :=
    (innerSL ℝ slowAxis).comp (ContinuousLinearMap.apply ℝ ScoreSpace slowAxis)
  rw [real_inner_comm]
  change L (∫ p, (core t).indicator (fun u ↦ jointHessian q (0, u)) p ∂unitLaw) = _
  have hi : Integrable ((core t).indicator (fun p ↦ jointHessian q (0, p))) unitLaw := hv.restrict
  rw [← L.integral_comp_comm hi]
  apply integral_congr_ae
  filter_upwards [] with p
  by_cases hp : p ∈ core t
  · simp only [indicator_of_mem hp]
    exact real_inner_comm (jointHessian q (0, p) slowAxis) slowAxis
  simp [hp]

/-- The retained interval can include any specified compact core. -/
theorem slow_choose_core_closed (hs : 0 < q.1.2) (ha : q.2.1 ∈ Icc (-1 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ |⟪centerMean q (core t) slowAxis, slowAxis⟫ +
      (∫ p, rightScore q.2.1 q.2.2 p ^ 2 ∂unitLaw)| < ε := by
  let H (p : ℝ) := ⟪jointHessian q (0, p) slowAxis, slowAxis⟫
  obtain ⟨hi, hI⟩ := slow_information hs ha hb
  obtain ⟨δ, _, hp, ht⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have hl : Tendsto (fun k ↦ ∫ p, (core (δ k)).indicator H p ∂unitLaw)
      atTop (𝓝 (∫ p, H p ∂unitLaw)) := by
    apply tendsto_integral_of_dominated_convergence (fun p ↦ ‖H p‖)
      (fun k ↦ (hi.indicator measurableSet_Icc).aestronglyMeasurable) hi.norm
    · intro k
      filter_upwards [] with p
      exact norm_indicator_le_norm_self _ _
    · filter_upwards [show ∀ᵐ p ∂unitLaw, p ∈ Ioo (0 : ℝ) 1 from
        ae_restrict_mem measurableSet_Ioo] with p h
      apply tendsto_const_nhds.congr'
      filter_upwards [ht.eventually_lt_const h.1,
        ht.eventually_lt_const (sub_pos.mpr h.2)] with k hk hk'
      exact (indicator_of_mem (show p ∈ core (δ k) from ⟨hk.le, by linarith⟩) H).symm
  obtain ⟨k, h, h'⟩ := ((ht.eventually_lt_const hd).and
    (hl.eventually (Metric.ball_mem_nhds _ he))).exists
  refine ⟨δ k, hp k, h.le, ?_⟩
  rw [slow_center_projection hs (hp k)]
  simpa [dist_eq_norm, H, hI] using h'

theorem slow_choose_core (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ |⟪centerMean q (core t) slowAxis, slowAxis⟫ +
      (∫ p, rightScore q.2.1 q.2.2 p ^ 2 ∂unitLaw)| < ε :=
  slow_choose_core_closed hs ⟨by linarith [ha.1], ha.2.le⟩ hb hd he

end Asymptotics.FKMLRegular
