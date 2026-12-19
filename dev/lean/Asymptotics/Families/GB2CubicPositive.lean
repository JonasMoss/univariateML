module

public import Asymptotics.Families.GB2CubicZoom
public import Asymptotics.Families.GB2CubicFit
public import Asymptotics.Basic.Decorrelation
import Asymptotics.Families.RateupGlobalWindows
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic

set_option linter.style.header false

/-! # The limiting GB2 fit leaves the sharp face

On every positive compact width interval starting at zero, there is
almost surely a trial with positive gain. Divide the Gaussian values
by the cube of the zoom radius. The law then stays fixed, the cubic
penalty vanishes and the mixed moments against each fixed earlier
value tend to zero.

## Deviations

This concerns the compact fixed-rate experiment. The positive trial
is random and the argument does not give a lower quantile for its width.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope LeftGB2DoubleParetoExperiment
open RateupArgmaxUnique
noncomputable section

variable {A B T : ℝ} {Q : Measure Paths} [IsProbabilityMeasure Q]

private def zoom (n : ℕ) (f : Paths) := (radius n ^ 3)⁻¹ * f (near n)

theorem Marginals.gain_near_zero (hm : Marginals A B T Q)
    (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    ∀ᵐ f ∂Q, ∀ ε : ℝ, 0 < ε → ∃ s : Window, width T s ∈ Ioo 0 ε ∧
      0 < (f + driftPath A B T : Paths) s := by
  obtain ⟨hG,hC⟩ := gaussian_marginals_process Q _ (cov_psd hA hB hT) hm
  have hμ := RateupGlobalWindows.centered_eval_mean Q _ hm
  let V := information A B * T^3
  have hv : 0 < V := mul_pos (information_pos hA hB) (pow_pos hT _)
  have hz (n) : HasGaussianLaw (zoom n) Q :=
    (hG.hasGaussianLaw_eval (near n)).fun_smul _
  have hmz (n) : (∫ f, zoom n f ∂Q) = 0 := by
    unfold zoom
    rw [integral_const_mul,hμ,mul_zero]
  have hvz (n) : Var[zoom n;Q] = V := by
    unfold zoom
    rw [variance_const_mul,← covariance_self (continuous_eval_const _).measurable.aemeasurable,
      hC,covariance,cov_diag (width_bounds hT _).1,width_near]
    have hp := radius_pos n
    unfold V
    field_simp
  have hl (n) : HasLaw (zoom n) (gaussianReal 0 V.toNNReal) Q := by
    refine ⟨(hz n).aemeasurable,?_⟩
    rw [(hz n).map_eq_gaussianReal,hmz,hvz]
  have hs (n) : (∫ f, zoom n f ^ 2 ∂Q) = V := by
    rw [← variance_of_integral_eq_zero (hz n).aemeasurable (hmz n),hvz]
  have hc (i) : Tendsto (fun n ↦ ∫ f, zoom i f * zoom n f ∂Q) atTop (𝓝 0) := by
    have h := (cov_vanish hA hB hT (near i)).const_mul ((radius i ^ 3)⁻¹)
    rw [mul_zero] at h
    apply h.congr
    intro n
    rw [← hC]
    simp only [ProbabilityTheory.covariance,hμ,sub_zero,zoom,
      mul_assoc,mul_left_comm _ (radius n ^ 3)⁻¹,integral_const_mul]
  let _ : NullSingletonClass (gaussianReal 0 V.toNNReal) :=
    nullSingletonClass_gaussianReal (Real.toNNReal_pos.mpr hv).ne'
  have hr : Tendsto (fun n ↦ V/2 * radius n ^ 3) atTop (𝓝 0) := by
    simpa using (radius_limit.pow 3).const_mul (V/2)
  have hx := Decorrelation.crosses_frequently (measure_singleton 0)
    (fun n ↦ (continuous_eval_const (near n)).measurable.const_mul ((radius n ^ 3)⁻¹))
    hl (fun n ↦ (hz n).memLp_two) hv hs hc hr
  filter_upwards [hx] with f hf
  intro ε hε
  have ht : Tendsto (fun n ↦ T * radius n ^ 2) atTop (𝓝 0) := by
    simpa using (radius_limit.pow 2).const_mul T
  obtain ⟨n, hn, he⟩ := (hf.and_eventually (ht.eventually (gt_mem_nhds hε))).exists
  refine ⟨near n, ?_, ?_⟩
  · rw [width_near]
    exact ⟨mul_pos hT (pow_pos (radius_pos n) _), he⟩
  change V/2 * radius n ^ 3 < (radius n ^ 3)⁻¹ * f (near n) at hn
  rw [← div_eq_inv_mul,lt_div_iff₀ (pow_pos (radius_pos n) 3)] at hn
  simp only [ContinuousMap.add_apply,driftPath,ContinuousMap.coe_mk,width_near]
  unfold V at hn
  linarith only [hn]

theorem Marginals.gain (hm : Marginals A B T Q)
    (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    ∀ᵐ f ∂Q, ∃ s : Window, 0 < (f + driftPath A B T : Paths) s := by
  filter_upwards [hm.gain_near_zero hA hB hT] with f hf
  obtain ⟨s, _, hs⟩ := hf T hT
  exact ⟨s, hs⟩

theorem Marginals.positive (hm : Marginals A B T Q)
    (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    ∀ᵐ f ∂Q, 0 < (solution A B T f).1 ∧ 0 < (solution A B T f).2 := by
  obtain ⟨hG,hC⟩ := gaussian_marginals_process Q _ (cov_psd hA hB hT) hm
  have hv : Var[fun f : Paths ↦ f lo;Q] = 0 := by
    rw [← covariance_self (continuous_eval_const _).measurable.aemeasurable,hC]
    simp [covariance,covKernel]
  have he := ae_eq_integral_of_variance_eq_zero (hG.hasGaussianLaw_eval lo).memLp_two hv
  rw [RateupGlobalWindows.centered_eval_mean Q _ hm lo] at he
  filter_upwards [he,hm.gain hA hB hT] with f hf hg
  obtain ⟨t,ht⟩ := hg
  let g := f + driftPath A B T
  have hx : 0 < g (best g) := ht.trans_le (best_max g (mem_univ t))
  refine ⟨(width_bounds hT (best g)).1.lt_of_ne ?_,hx⟩
  intro hw
  have hl := (width_strict hT).injective ((width_lo T).trans hw)
  rw [← hl] at hx
  change f lo = 0 at hf
  simp [g,driftPath,hf] at hx

/-- With probability tending to one, a strictly positive width beats
the true sharp likelihood inside even a small fixed rescaled window. -/
theorem beat_truth {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (sample : IIDSample P (law A B)) :
    Tendsto (fun n ↦ P {ω | ∀ w ∈ Ioc 0 (step n*T),
      (∑ i ∈ Finset.range n, GB2LogLaw.logDensity 0 w⁻¹ (A*w) (B*w) (sample.obs i ω)) ≤
        ∑ i ∈ Finset.range n, limitLog A B 0 (sample.obs i ω)}) atTop (𝓝 0) := by
  obtain ⟨M,hm,hL⟩ := likelihood_limit hA hB hT sample
  let F := {f : Paths | ∀ s, f s ≤ 0}
  have hf : IsClosed F := by
    simp only [F,ofPred_forall]
    exact isClosed_iInter fun s ↦ isClosed_le (continuous_eval_const s) continuous_const
  have h0 : (M : Measure Paths).map (fun f ↦ f + driftPath A B T) F = 0 := by
    rw [Measure.map_apply_of_aemeasurable hL.aemeasurable_limit hf.measurableSet]
    apply measure_eq_zero_iff_ae_notMem.mpr
    filter_upwards [hm.gain hA hB hT] with f hg
    obtain ⟨s,hs⟩ := hg
    exact fun h ↦ hs.not_ge (h s)
  have hl := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hL.tendsto hf
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro ε hε
  have he := eventually_lt_of_limsup_lt (hl.trans_lt (h0.trans_lt hε))
    (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (likelihood hA hB hT sample n)) F)
      from ⟨⊤,.of_forall fun _ ↦ le_top⟩)
  filter_upwards [he] with n hn
  change (P.map (likelihood hA hB hT sample n)) F < ε at hn
  rw [Measure.map_apply_of_aemeasurable (hL.forall_aemeasurable n) hf.measurableSet] at hn
  refine lt_of_le_of_lt (measure_mono ?_) hn
  intro ω hw s
  change (∑ i ∈ Finset.range n, ratio A B (step n*width T s) (sample.obs i ω)) ≤ 0
  rcases (scaled_width hT n s).eq_or_lt with hz|hp
  · simp [← hz]
  simp_rw [ratio_eq hA hB hp,Finset.sum_sub_distrib]
  exact sub_nonpos.mpr (hw _ ⟨hp,mul_le_mul_of_nonneg_left (width_bounds hT s).2 (step_nonneg n)⟩)

end
end Asymptotics.GB2Cubic
end
