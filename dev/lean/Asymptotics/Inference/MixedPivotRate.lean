module

public import Asymptotics.Inference.Pivot
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.GEVReported

set_option linter.style.header false

public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {α : ℝ}

/-- The actual estimated shape and endpoint scale of the global GPD fit
give the correct fractional normalization in probability. -/
theorem global_plugin_rate {c : ℝ} (hc : 0 < c) (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    TendstoInMeasure P
      (fun n ω ↦ (endpointScale (shapeEstimate m n ω) n / endpointEstimate m n ω) /
        (endpointScale α n / c)) atTop (fun _ ↦ 1) := by
  let := poissonLaw_probability α
  have h := global_joint_limit_scaled hc hα hα2 s m hm
  have hA := h.continuous_comp (g := Prod.snd) continuous_snd
  have hC := h.continuous_comp (g := Prod.fst) continuous_fst
  have hAt := boundedInProbability_of_limit hA
  have hCt := boundedInProbability_of_limit hC
  have hAc : BoundedInProbability P
      (fun n ω ↦ Real.sqrt (n:ℝ)*(shapeEstimate m n ω-α)) := by
    simpa only [Function.comp_def, Prod.snd, rootNError, smul_eq_mul] using hAt
  have hCc : Consistent P (endpointEstimate m) c := by
    apply Inference.consistent_of_tight_rate (endpointScale_tendsto_atTop (by linarith : 0 < α))
    exact hCt
  exact Inference.scaled_exponent_rate_plugin (by linarith) hc hAc hCc


/-- Fractional GPD endpoint pivot with both normalization factors estimated.
Only the critical values, not the normalization, remain to be plugged in. -/
theorem global_estimated_pivot_limit {c : ℝ} (hc : 0 < c) (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution
      (fun n ω ↦ (endpointScale (shapeEstimate m n ω) n / endpointEstimate m n ω) *
        (endpointEstimate m n ω-c)) atTop
      (fun z : PoissonSpace × ℝ ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal)) := by
  let := poissonLaw_probability α
  have h := global_joint_limit_scaled hc hα hα2 s m hm
  have hX := h.continuous_comp (g := fun z : ℝ × ℝ ↦ z.1/c) (continuous_fst.div_const _)
  have hl : TendstoInDistribution
      (fun n ω ↦ (endpointScale α n/c)*(endpointEstimate m n ω-c)) atTop
      (fun z : PoissonSpace × ℝ ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal)) := by
    apply hX.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun z ↦ ?_)
    · dsimp
      ring
    · change c*poissonRoot α z.1/c = _
      field_simp
  apply Inference.estimated_rate_limit hl (global_plugin_rate hc hα hα2 s m hm)
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact div_ne_zero (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _).ne' hc.ne'
  · intro n
    have hA := shapeEstimate_measurable m n
    have hS := endpointEstimate_measurable m n
    unfold endpointScale
    exact ((measurable_const.pow hA.inv).div hS).aemeasurable
  · exact fun n ↦ (endpointEstimate_measurable m n).aemeasurable

end Asymptotics.Endpoint.GPDJoint

namespace Asymptotics.Endpoint.GEV
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The global GEV fit provides both the root-n shape tightness and
consistency of the physical endpoint scale needed for rate plug-in. -/
theorem global_plugin_rate {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    TendstoInMeasure P
      (fun n ω ↦ (endpointScale (chart (m.estimate n ω)).2.2 n /
        (chart (m.estimate n ω)).2.1) / (endpointScale α n / a))
      atTop (fun _ ↦ 1) := by
  let := poissonLaw_probability α
  have h := rootN_chart_limit_at ha h1 h2 s m hm
  have hA := h.continuous_comp (g := fun q : Param ↦ q.2.2) (by fun_prop)
  have hS := h.continuous_comp (g := fun q : Param ↦ q.2.1) (by fun_prop)
  have hAt := boundedInProbability_of_limit hA
  have hSt := boundedInProbability_of_limit hS
  have hAc : BoundedInProbability P
      (fun n ω ↦ Real.sqrt (n:ℝ)*((chart (m.estimate n ω)).2.2-α)) := by
    convert hAt using 1
    funext n ω
    unfold Function.comp rootNError
    dsimp only
    rcases chart (m.estimate n ω) with ⟨e,b,d⟩
    rfl
  have hSc : Consistent P (fun n ω ↦ (chart (m.estimate n ω)).2.1) a := by
    apply Inference.consistent_of_tight_rate (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
    convert hSt using 1
    funext n ω
    unfold Function.comp rootNError
    dsimp only
    rcases chart (m.estimate n ω) with ⟨e,b,d⟩
    rfl
  exact Inference.scaled_exponent_rate_plugin (by linarith) ha hAc hSc


/-- Fractional GEV endpoint pivot with estimated exponent and scale. -/
theorem global_estimated_pivot_limit {e0 a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param)
    (hm : GlobalFitsAt e0 s m) :
    let := poissonLaw_probability α
    TendstoInDistribution
      (fun n ω ↦ (endpointScale (chart (m.estimate n ω)).2.2 n /
        (chart (m.estimate n ω)).2.1) *((chart (m.estimate n ω)).1-e0)) atTop
      (fun z : PoissonSpace × Nuisance ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
  let := poissonLaw_probability α
  have h := global_joint_limit_at ha h1 h2 s m hm
  have hX := h.continuous_comp (g := Prod.fst) continuous_fst
  have hl : TendstoInDistribution
      (fun n ω ↦ (endpointScale α n/a)*((chart (m.estimate n ω)).1-e0)) atTop
      (fun z : PoissonSpace × Nuisance ↦ poissonRoot α z.1) (fun _ ↦ P)
      ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
    apply hX.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun z ↦ rfl)
    change Edge.scale (coefficient a α) α n * _ = _
    rw [scale_eq ha (by linarith : 0 < α)]
    rfl
  apply Inference.estimated_rate_limit hl (global_plugin_rate ha h1 h2 s m hm)
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact div_ne_zero (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _).ne' ha.ne'
  · intro n
    have hm' := m.measurable_estimate n
    unfold endpointScale chart
    exact (by fun_prop : Measurable _).aemeasurable
  · intro n
    have hm' := m.measurable_estimate n
    unfold chart
    exact (by fun_prop : Measurable _).aemeasurable

end Asymptotics.Endpoint.GEV
end
