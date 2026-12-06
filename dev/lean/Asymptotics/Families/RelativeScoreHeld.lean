module

public import Asymptotics.Families.RelativeScoreLLN
public import Asymptotics.Families.C1Held

set_option linter.style.header false

/-! # Restriction of the dimension-free relative-score likelihood to affine slices -/
@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.Held

variable {d k : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable def relative_restrict {p : InteriorPoint E} {L : X → E → ℝ}
    {g : X → E → E} {H : X → E →L[ℝ] E}
    (h : RelativeScoreLLN.LocalData ν p L g H) (A : F →L[ℝ] E)
    (ha : Isometry A) (t : F) :
    RelativeScoreLLN.LocalData ν (point A p t)
      (fun x z ↦ L x (chart A p.truth t z))
      (fun x z ↦ A.adjoint (g x (chart A p.truth t z)))
      (fun x ↦ compress A (H x)) := by
  have hc (z : F) : chart A p.truth t z ∈ Metric.closedBall p.truth h.radius ↔
      z ∈ Metric.closedBall t h.radius := by
    simp only [Metric.mem_closedBall, chart, dist_eq_norm, add_sub_cancel_left]
    rw [ha.norm_map_of_map_zero (map_zero A)]
  have hd (z : F) : HasFDerivAt (chart A p.truth t) A z := by
    unfold chart
    exact (A.hasFDerivAt.comp z ((hasFDerivAt_id z).sub_const t)).const_add _
  have ht : chart A p.truth t t=p.truth := by simp [chart]
  refine { radius := h.radius
           radius_pos := h.radius_pos
           ball_subset := fun z hz ↦ h.ball_subset ((hc z).mpr hz)
           deriv_log := ?_
           continuous_score := ?_
           measurable_score := ?_
           measurable_hessian := (compress A).continuous.measurable.comp h.measurable_hessian
           integrable_hessian := (compress A).integrable_comp h.integrable_hessian
           deriv_score_ae := ?_
           envelope := fun x ↦ ‖A.adjoint‖*h.envelope x
           integrable_envelope := h.integrable_envelope.const_mul _
           bound := ?_ }
  · intro x z hz
    have hh := (h.deriv_log x _ ((hc z).mpr hz)).comp z (hd z)
    apply hh.congr_fderiv
    ext v
    exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
  · intro x
    exact A.adjoint.continuous.comp_continuousOn
      ((h.continuous_score x).comp (by unfold chart; fun_prop) (fun z hz ↦ (hc z).mpr hz))
  · intro z hz
    exact A.adjoint.continuous.measurable.comp (h.measurable_score _ ((hc z).mpr hz))
  · filter_upwards [h.deriv_score_ae] with x hx
    have h' : HasFDerivAt (g x) (H x) (chart A p.truth t t) := by rw [ht]; exact hx
    exact A.adjoint.hasFDerivAt.comp t (h'.comp t (hd t))
  · filter_upwards [h.bound] with x hx
    intro z hz
    change ‖A.adjoint (g x (chart A p.truth t z))-A.adjoint (g x (chart A p.truth t t))‖≤_
    rw [ht,← map_sub]
    have hdist : ‖chart A p.truth t z-p.truth‖=‖z-t‖ := by
      simp only [chart,add_sub_cancel_left]
      exact ha.norm_map_of_map_zero (map_zero A) _
    have hh := (A.adjoint.le_opNorm _).trans
      (mul_le_mul_of_nonneg_left (hx _ ((hc z).mpr hz)) (norm_nonneg _))
    rw [hdist,← mul_assoc] at hh
    exact hh

theorem relative_mean_hessian_restrict {p : InteriorPoint E} {L : X → E → ℝ}
    {g : X → E → E} {H : X → E →L[ℝ] E}
    (h : RelativeScoreLLN.LocalData ν p L g H) (A : F →L[ℝ] E)
    {I : Matrix (Fin d) (Fin d) ℝ}
    (hm : (∫ x,H x ∂ν) = -op I) :
    (∫ x,compress A (H x) ∂ν) = -op (information A I) := by
  rw [(compress A).integral_comp_comm h.integrable_hessian,hm,map_neg,information_operator,compress_apply]

end Asymptotics.Held
