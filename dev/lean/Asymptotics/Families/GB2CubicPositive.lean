module

public import Asymptotics.Families.GB2CubicFit

set_option linter.style.header false

/-! # The limiting GB2 fit leaves the sharp face

On every positive compact width interval starting at zero, there is
almost surely a trial with positive gain. This is the cubic Gaussian
window result for the GB2 covariance. The limit law therefore puts no
mass on paths below the sharp likelihood.

## Deviations

This concerns the compact fixed-rate experiment. The positive trial
is random and the argument does not give a lower quantile for its width.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift GB2DoubleParetoEnvelope LeftGB2DoubleParetoExperiment
noncomputable section

variable {A B T : ℝ} {Q : Measure Paths} [IsProbabilityMeasure Q]

theorem Marginals.gain (hm : Marginals A B T Q)
    (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) :
    ∀ᵐ f ∂Q, ∃ s : Window, 0 < (f + driftPath A B T : Paths) s := by
  filter_upwards [CubicGaussian.positive (conditions hA hB hT) hm hT (information_pos hA hB)]
    with f hf
  exact ⟨_,hf.2⟩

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
