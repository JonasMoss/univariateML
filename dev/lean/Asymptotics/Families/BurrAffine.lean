module

public import Asymptotics.Families.BurrRegular
public import Asymptotics.Held.Affine

import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped ENNReal

namespace Asymptotics.Burr

open Held

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {p : Parameter} {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- An arbitrary linear embedding (not necessarily isometric) still
restricts the local likelihood. The smaller ball accounts for its norm. -/
noncomputable def local_restrict_general (hp : p ∈ reportedDomain)
    (A : F →L[ℝ] Parameter) (t : F) :
    LocalLikelihood (ν := reportedLaw p) (point A (reportedInterior p hp) t)
      (fun y z ↦ reportedLogDensity y (chart A p t z))
      (fun y z ↦ A.adjoint (score y (chart A p t z)))
      (fun y z ↦ compress A (hessian y (chart A p t z))) := by
  let h := localLikelihood hp
  let r := h.radius/(1+‖A‖)
  have hr : 0 < r := div_pos h.radius_pos (by positivity)
  have hc (z : F) (hz : z ∈ Metric.closedBall t r) :
      chart A p t z ∈ Metric.closedBall p h.radius := by
    rw [Metric.mem_closedBall,dist_eq_norm,chart,add_sub_cancel_left]
    have hz' := Metric.mem_closedBall.mp hz
    rw [dist_eq_norm] at hz'
    have hh := (A.le_opNorm (z-t)).trans (mul_le_mul_of_nonneg_left hz' (norm_nonneg A))
    have he : r*(1+‖A‖) = h.radius := by unfold r;field_simp
    linarith
  have hd (z : F) : HasFDerivAt (chart A p t) A z := by
    unfold chart
    exact (A.hasFDerivAt.comp z ((hasFDerivAt_id z).sub_const t)).const_add _
  refine { radius := r
           radius_pos := hr
           ball_subset := fun z hz ↦ h.ball_subset (hc z hz)
           deriv_log := ?_
           deriv_gradient := ?_
           continuous_hessian := ?_
           measurable_hessian := ?_
           envelope := fun y ↦ ‖compress A‖*h.envelope y
           integrable_envelope := h.integrable_envelope.const_mul _
           bound := ?_ }
  · intro y z hz
    have hh := (h.deriv_log y _ (hc z hz)).comp z (hd z)
    apply hh.congr_fderiv
    ext v
    exact (ContinuousLinearMap.adjoint_inner_left A v _).symm
  · intro y z hz
    exact A.adjoint.hasFDerivAt.comp z ((h.deriv_gradient y _ (hc z hz)).comp z (hd z))
  · intro y
    exact (compress A).continuous.comp_continuousOn
      ((h.continuous_hessian y).comp (by unfold chart;fun_prop) (fun z hz ↦ hc z hz))
  · intro z hz
    exact (compress A).continuous.measurable.comp (h.measurable_hessian _ (hc z hz))
  · intro y z hz
    exact ((compress A).le_opNorm _).trans
      (mul_le_mul_of_nonneg_left (h.bound y _ (hc z hz)) (norm_nonneg _))

/-- Uniform confinement and the local information restrict to every
injective affine chart with a continuous left inverse. -/
theorem mle_limit_affine_log (hp : p ∈ reportedDomain) (sample : IIDSample P (reportedLaw p))
    (A : F →L[ℝ] Parameter) (ha : Function.Injective A) (t : F)
    (B : Parameter → F) (hB : Continuous B) (hleft : ∀ z, B (chart A p t z) = z)
    (m : EstimatorSequence Ω F)
    (hm : MaximizesInProbability sample (fun y z ↦ reportedLogDensity y (chart A p t z))
      (point A (reportedInterior p hp) t).domain m) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t
      (Held.information A (Burr.information p)) := by
  have ht : chart A p t t = p := by simp [chart]
  have hBt : B p = t := by simpa [ht] using hleft t
  have htDomain : t ∈ (point A (reportedInterior p hp) t).domain := (point A (reportedInterior p hp) t).truth_mem
  obtain ⟨K,hK,hKd,δ,hδ,hconf⟩ := reported_confines hp sample
  have hc : Consistent P m.estimate t := by
    apply consistent_of_positive_excludes_chart m (chart A p t) B
      (C := meanGap sample reportedLogDensity p) (K := K) (domain := reportedDomain)
      (slack := fun _ _ ↦ 0) ⟨δ,hδ,hconf⟩ ?_ ?_ ?_
    · intro ε hε
      let S := K ∩ {q | ε ≤ dist (B q) t}
      have hS : IsCompact S := hK.inter_right
        (isClosed_le continuous_const (hB.dist continuous_const))
      apply reported_compact_separation hp sample hS (inter_subset_left.trans hKd)
      intro hh
      have h := hh.2
      change ε ≤ dist (B p) t at h
      rw [hBt,dist_self] at h
      exact (not_le_of_gt hε) h
    · exact tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ tendsto_const_nhds)
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
        (Eventually.of_forall fun _ ↦ bot_le)
      apply Eventually.of_forall
      intro n
      apply measure_mono
      intro w hw hg
      apply hw
      refine ⟨hg.1,hleft _,?_⟩
      have h := hg.2 htDomain
      change sampleLogLikelihood sample reportedLogDensity n w (chart A p t t) ≤
        sampleLogLikelihood sample reportedLogDensity n w (chart A p t (m.estimate n w)) at h
      rw [ht] at h
      unfold meanGap empiricalMean
      exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹))
  have hs := scoreMoments_restrict (scoreMoments hp) A ha
  have h' := local_restrict_general hp A t
  have he := h'.efficient (sample := sample) m hs.posDef
    (by simpa [point,chart,reportedInterior] using mean_hessian_restrict (localLikelihood hp) A (mean_hessian hp))
    (by simpa [point,chart,reportedInterior] using hs.measurable_score)
    (by simpa [point,chart,reportedInterior] using hs.square_integrable)
    (by simpa [point,chart,reportedInterior] using hs.centered)
    (by simpa [point,chart,reportedInterior] using hs.variance)
    hc hm.tendsto_failure_isMaxOn
  exact ⟨hc,he.2⟩

end Asymptotics.Burr

end
