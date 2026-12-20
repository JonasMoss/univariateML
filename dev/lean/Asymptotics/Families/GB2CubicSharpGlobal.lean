module

public import Asymptotics.Families.GB2CubicRates
public import Asymptotics.Families.GB2CubicImprove

set_option linter.style.header false

/-! # Excluding the entire double Pareto face

Separation in the asymmetric exponential family first localizes every
competitive sharp trial. A common positive width then improves all of
them. Compact attainment in the localized region supplies one finite
trial beating the entire unrestricted sharp family.

## Deviations

This rules out sharp global winners. It does not by itself guarantee
attainment or exclude the other limits of the GB2 family.
-/

public section
open Real Filter Topology MeasureTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift SgedSubunit

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T : ℝ}

theorem sharp_away (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {b : ℝ} (hb : 0 < b) :
    Tendsto (fun n ↦ P {ω | ∃ q ∈ fixedRateDomain, b ≤ ‖q-center‖^2 ∧
      jointLog n (data s ω) 0 (0,A,B) ≤ jointLog n (data s ω) 0 (regular A B q)})
      atTop (𝓝 0) := by
  let p := sharpModel A B
  have hp := sharp_mem hA hB
  let t : IIDSample P (SgedKernel.law p) :=
    ⟨s.obs,s.independent,fun i ↦ (sharp_law hA hB) ▸ s.law i⟩
  have he : fixedRateReport p p = center := by
    have h := fixedRateReport_chart hp (fixedTruth_mem p)
    rw [fixedRateChart_truth] at h
    exact h
  have hc : ContinuousAt (fun w ↦ ‖fixedRateReport p w-center‖^2) p :=
    ((fixedRateReport_continuousAt hp).sub continuousAt_const).norm.pow 2
  obtain ⟨ε,hε,hδ⟩ := Metric.mem_nhds_iff.mp
    (hc.eventually (gt_mem_nhds (by simpa [he] using hb : ‖fixedRateReport p p-center‖^2 < b)))
  obtain ⟨δ,hd,G,hG,h⟩ := fixed_excludes_away hp t hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hG
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  rintro ω ⟨q,hq,hb',hw⟩ hω
  have ha (z : Triple) (hz : z ∈ fixedRateDomain) :
      jointLog n (data s ω) 0 (regular A B z) =
        sampleLogLikelihood t SgedKernel.logDensity n ω (fixedRateChart p z) :=
    (jointLog_sharp _ _ _).trans (Finset.sum_congr rfl fun i _ ↦
      (sharp_criterion hA hB hz _).trans (fixedCriterion_eq hp hz _))
  rw [← regular_center,ha q hq,ha center (fixedTruth_mem p),
    show fixedRateChart p center = p from fixedRateChart_truth p] at hw
  have hfar : ε ≤ dist (fixedRateChart p q) p := by
    by_contra! hn
    have hh : ‖fixedRateReport p (fixedRateChart p q)-center‖^2 < b :=
      hδ (Metric.mem_ball.mpr hn)
    rw [fixedRateReport_chart hp hq] at hh
    exact hh.not_ge hb'
  exact (hd.trans (h n ω hω _ ⟨fixedRateChart_mem hp hq,hfar⟩)).not_ge
    (sub_nonpos.mpr (mul_le_mul_of_nonneg_left hw (by positivity : 0 ≤ (n:ℝ)⁻¹)))

theorem sharp_rates (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B))
    {η : ℝ≥0∞} (hη : 0 < η) :
    ∃ M : ℝ, 0 < M ∧ ∀ᶠ n : ℕ in atTop, P {ω | ∃ q ∈ fixedRateDomain,
      jointLog n (data s ω) 0 (0,A,B) ≤ jointLog n (data s ω) 0 (regular A B q) ∧
      M / sqrt (n:ℝ) < ‖q-center‖} < η := by
  obtain ⟨b,hb,h⟩ := competitor_rates hA hB s
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨M,hM,hm⟩ := h 0 le_rfl _ hη'
  refine ⟨M,hM,?_⟩
  filter_upwards [hm,(sharp_away hA hB s hb).eventually (gt_mem_nhds hη')] with n hn hn'
  have hh := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hh
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hh
  rintro ω ⟨q,hq,hw,hfar⟩
  rcases le_total b (‖q-center‖^2) with hb'|hb'
  · exact Or.inr ⟨q,hq,hb',hw⟩
  exact Or.inl ⟨q,hq,0,le_rfl,by simpa [energy],by simpa using hw,fun h ↦ hfar.not_ge h.1⟩

theorem domain_ball {q : Triple} (hn : ‖q - center‖ ≤ 1 / 2) : q ∈ fixedRateDomain := by
  have h (i) := (PiLp.norm_apply_le (q - center) i).trans hn
  have h₁ : |q 1-1| ≤ 1 / 2 := by simpa [center] using h 1
  have h₂ : |q 2-1| ≤ 1 / 2 := by simpa [center] using h 2
  exact ⟨by linarith [(abs_le.mp h₁).1],by linarith [(abs_le.mp h₂).1]⟩

/-- The regular parameters of a ball around the sharp fit, of radius at most one half. -/
@[expose] noncomputable def box (hA : 0 < A) (hB : 0 < B) {r : ℝ} (hr : 0 ≤ r) : Search where
  region := regular A B '' Metric.closedBall center (min r (1 / 2))
  compact := (isCompact_closedBall _ _).image (by unfold regular; fun_prop)
  ne := ⟨_,center,Metric.mem_closedBall_self (le_min hr (by norm_num)),rfl⟩
  pos := by
    rintro _ ⟨q,hq,rfl⟩
    rw [Metric.mem_closedBall,dist_eq_norm,le_min_iff] at hq
    exact ⟨mul_pos hA (domain_ball hq.2).1,mul_pos hB (domain_ball hq.2).2⟩

private theorem sharp_maximum (hA : 0 < A) (hB : 0 < B) (n : ℕ) (x : ℕ → ℝ)
    (hloc : ∀ q ∈ fixedRateDomain, jointLog n x 0 (0, A, B) ≤ jointLog n x 0 (regular A B q) →
      ‖q - center‖ ≤ 1 / 2) :
    ∃ q ∈ fixedRateDomain, ∀ z ∈ fixedRateDomain,
      jointLog n x 0 (regular A B z) ≤ jointLog n x 0 (regular A B q) := by
  obtain ⟨_,⟨q,hq,rfl⟩,_,hmax⟩ := attained (box hA hB (r := 1/2) (by norm_num)) n x le_rfl
  refine ⟨q,domain_ball (by simpa [dist_eq_norm] using hq),?_⟩
  intro z hz
  by_cases h : jointLog n x 0 (0,A,B) ≤ jointLog n x 0 (regular A B z)
  · exact hmax _ (mem_image_of_mem _ (by simpa [dist_eq_norm] using hloc z hz h))
  · exact (lt_of_not_ge h).le.trans (hmax _ ⟨center,by simp,regular_center A B⟩)

/-- One finite trial beats the unrestricted sharp maximum, even with
any prescribed positive cap T on the rescaled width. -/
theorem beat_all_sharp (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ q ∈ fixedRateDomain, ∃ u ∈ Ioc 0 (step n*T),
      (∀ z ∈ fixedRateDomain, jointLog n (data s ω) 0 (regular A B z) ≤
        jointLog n (data s ω) 0 (regular A B q)) ∧
      jointLog n (data s ω) 0 (regular A B q) <
        jointLog n (data s ω) u (regular A B q)}) atTop (𝓝 0) := by
  refine tendsto_order.2 ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨M,hM,hm⟩ := sharp_rates hA hB s hη'
  let R := (A+B+1)*M
  have hR : 0 < R := by unfold R; positivity
  have hd := (tendsto_nhdsWithin_iff.mp step_limit).1.sqrt.mul_const (R/T)
  rw [sqrt_zero,zero_mul] at hd
  have hu := common_width hA hB hT s hd (fun _ ↦ by positivity)
  simp only [rootN_radius hT] at hu
  have hr : Tendsto (fun n : ℕ ↦ M / sqrt (n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [hm,hu.eventually (gt_mem_nhds hη'),
    hr.eventually (gt_mem_nhds (show (0:ℝ) < 1/2 by norm_num))] with n hn hn' hsmall
  have hh := ENNReal.add_lt_add hn hn'
  rw [ENNReal.add_halves] at hh
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _)) hh
  intro ω hw
  refine or_iff_not_imp_left.mpr fun hgood ↦ ?_
  rintro ⟨u,hu,hgain⟩
  have hloc (q) (hq : q ∈ fixedRateDomain) (he : jointLog n (data s ω) 0 (0,A,B) ≤
      jointLog n (data s ω) 0 (regular A B q)) : ‖q-center‖ ≤ M / sqrt (n:ℝ) :=
    le_of_not_gt fun hf ↦ hgood ⟨q,hq,he,hf⟩
  obtain ⟨q,hq,hmax⟩ := sharp_maximum hA hB n (data s ω)
    (fun z hz he ↦ (hloc z hz he).trans hsmall.le)
  have ht := hmax center (fixedTruth_mem (sharpModel A B))
  rw [regular_center] at ht
  apply hw
  refine ⟨q,hq,u,hu,hmax,?_⟩
  rw [joint_gain s n ω _ u]
  exact lt_add_of_pos_right _ (hgain _ _ _ (nearby_regular hA hB (hloc q hq ht)))

end Asymptotics.GB2Cubic
end
