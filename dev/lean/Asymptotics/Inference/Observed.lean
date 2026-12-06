module

public import Asymptotics.Local.Likelihood
import Mathlib.Analysis.Normed.Group.Continuity
import Mathlib.Analysis.Normed.Operator.Basic
import Mathlib.Topology.ContinuousMap.Compact

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Filter Topology MeasureTheory Set ProbabilityTheory
open scoped ENNReal

namespace Asymptotics

variable {Ω X E : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  [NormedAddCommGroup E] [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]
  [MeasurableSpace E] [BorelSpace E] {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

/-- The negative empirical Hessian at the fitted parameter. For positive
sample size this is the observed information per observation. -/
@[expose] noncomputable def observedInformation (sample : IIDSample P ν)
    (H : X → E → E →L[ℝ] E) (m : ℕ → Ω → E) (n : ℕ) (ω : Ω) : E →L[ℝ] E :=
  -empiricalMean sample (fun x ↦ H x (m n ω)) n ω

/-- Uniform probability control of the empirical Hessian on a sufficiently
small fixed ball, from the local continuous Hessian envelope. -/
theorem LocalLikelihood.uniform_hessian_near_truth
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (J : E →L[ℝ] E)
    (hmean : (∫ x, H x p.truth ∂ν) = -J) {c : ℝ} (hc : 0 < c) :
    ∃ r > 0, r ≤ h.radius ∧
      Tendsto (fun n ↦ P {ω | ∃ θ ∈ Metric.closedBall p.truth r,
        c ≤ ‖empiricalMean sample (fun x ↦ H x θ) n ω + J‖}) atTop (𝓝 0) := by
  let K := Metric.closedBall p.truth h.radius
  let : CompactSpace K := isCompact_iff_compactSpace.mp (isCompact_closedBall _ _)
  let : Nonempty K := ⟨⟨p.truth, Metric.mem_closedBall_self h.radius_pos.le⟩⟩
  let t : K := ⟨p.truth, Metric.mem_closedBall_self h.radius_pos.le⟩
  let : NormedAddCommGroup C(K, E →L[ℝ] E) := inferInstance
  let : NormedSpace ℝ C(K, E →L[ℝ] E) := inferInstance
  let f (x : X) (θ : K) := H x θ
  let v (x : X) : C(K, E →L[ℝ] E) := ⟨f x, (h.continuous_hessian x).domRestrict⟩
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr
    (fun θ ↦ h.measurable_hessian _ θ.prop)
  have hvi : Integrable v ν := h.integrable_envelope.mono' (f := v) hv.aestronglyMeasurable
    (ae_of_all _ fun x ↦ (ContinuousMap.norm_le (v x)
      ((norm_nonneg _).trans (h.bound x t t.prop))).mpr (fun θ ↦ h.bound x θ θ.prop))
  let w : C(K, E →L[ℝ] E) := ∫ x, v x ∂ν
  have hw (θ : K) : w θ = ∫ x, f x θ ∂ν :=
    (ContinuousMap.evalCLM ℝ θ).integral_comp_comm hvi |>.symm
  have hwt : w t = -J := (hw t).trans hmean
  have hu : TendstoInMeasure P (empiricalMean sample v) atTop (fun _ ↦ w) := by
    apply tendstoInMeasure_of_tendsto_ae _ (sample.empiricalMean_tendsto_ae hv hvi)
    intro n
    exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hv.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable
  obtain ⟨δ, hδ, hd⟩ := Metric.continuousAt_iff.mp w.continuous.continuousAt
    (c / 2) (by positivity)
  let r := min (δ / 2) h.radius
  have hr : 0 < r := lt_min (by positivity) h.radius_pos
  refine ⟨r, hr, min_le_right _ _, ?_⟩
  rw [tendstoInMeasure_iff_norm] at hu
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hu (c/2) (by positivity))
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω hω
  obtain ⟨θ, hθ, hb⟩ := hω
  by_contra hbad
  have ha : ‖empiricalMean sample v n ω - w‖ < c / 2 := lt_of_not_ge hbad
  let θ' : K := ⟨θ, Metric.mem_closedBall.mpr
    ((Metric.mem_closedBall.mp hθ).trans (min_le_right _ _))⟩
  have hd' : ‖w θ' + J‖ < c / 2 := by
    have hnear : dist θ' t < δ := (Metric.mem_closedBall.mp hθ).trans_lt
      ((min_le_left _ _).trans_lt (by linarith))
    simpa only [dist_eq_norm, hwt, sub_neg_eq_add] using hd hnear
  have he : (empiricalMean sample v n ω - w) θ' =
      empiricalMean sample (fun x ↦ H x θ) n ω - w θ' := by
    let ev := ContinuousMap.evalCLM ℝ θ' (M := E →L[ℝ] E)
    change ev (empiricalMean sample v n ω - w) = _
    simp only [empiricalMean, map_sub, map_smul, map_sum]
    rfl
  have hh := (ContinuousMap.norm_coe_le_norm (empiricalMean sample v n ω - w) θ').trans_lt ha
  rw [he] at hh
  have hh' := norm_add_le
    (empiricalMean sample (fun x ↦ H x θ) n ω - w θ') (w θ' + J)
  rw [← add_assoc, sub_add_cancel] at hh'
  linarith

/-- A continuous local Hessian with integrable envelope satisfies the
observed-information consistency theorem at every consistent estimator. -/
theorem LocalLikelihood.observed_information_consistent
    {p : InteriorPoint E} {ℓ : X → E → ℝ} {g : X → E → E}
    {H : X → E → E →L[ℝ] E} (h : LocalLikelihood (ν := ν) p ℓ g H)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω E)
    (hcons : Consistent P m.estimate p.truth)
    (J : E →L[ℝ] E) (hmean : (∫ x, H x p.truth ∂ν) = -J) :
    TendstoInMeasure P (observedInformation sample H m.estimate) atTop (fun _ ↦ J) := by
  rw [Consistent, tendstoInMeasure_iff_dist] at hcons
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨r, hr, _, hu⟩ := h.uniform_hessian_near_truth sample J hmean hε
  have hl := hu.add (hcons r hr)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hl) (Eventually.of_forall fun _ ↦ bot_le) ?_
  apply Eventually.of_forall
  intro n
  let A := {ω | ∃ θ ∈ Metric.closedBall p.truth r,
    ε ≤ ‖empiricalMean sample (fun x ↦ H x θ) n ω + J‖}
  let B := {ω | r ≤ dist (m.estimate n ω) p.truth}
  refine (measure_mono (t := A ∪ B) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hnear : dist (m.estimate n ω) p.truth < r
  · apply Or.inl
    refine ⟨m.estimate n ω, Metric.mem_closedBall.mpr hnear.le, ?_⟩
    change ε ≤ ‖observedInformation sample H m.estimate n ω - J‖ at hw
    rw [observedInformation, ← neg_add', norm_neg] at hw
    exact hw
  · exact Or.inr (le_of_not_gt hnear)

end Asymptotics
end
