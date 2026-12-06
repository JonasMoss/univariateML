module
public import Asymptotics.Families.LeftPGWThresholdTruth

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdCollar
open PowerLayerExperiment LeftPGWThresholdTruth
open WeibullClan
local notation "D" => UnivariateML.PGWEnvelope.chartDomain
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem compact_excludes (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    {K : Set PGW.Param} (hK : IsCompact K) (hKD : K⊆D) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ p∈K,
        (∑ i : Fin n,PGW.closedLog (s.obs i w) p)<∑ i : Fin n,truthLog a (s.obs i w) := by
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=Prod.fst) continuous_fst.continuousOn
  apply compact_log_exclusion ha s hK (p₀:=(0,0,0))
    (by intro h; have H := (hKD h).1; norm_num at H)
    PGW.closedLog (fun p hp ↦ PGW.closedLog_continuous (hKD hp))
    (fun p hp ↦ PGW.closedLog_integrable (hKD hp))
    (fun p hp ↦ PGW.closedLog_integral (hKD hp))
    (fun y ↦ (PGW.closedLog_continuousOn y).mono hKD) (log (max 1 B))
  intro y p hp
  exact (PGW.closedLog_upper (hKD hp) y).trans (log_le_log (hKD hp).1
    ((hB ⟨p,hp,rfl⟩).trans (le_max_right (1:ℝ) B)))

theorem window_pos (ha : 0<a) {l u : ℝ} (hl : 0≤l) (hu : l<u) :
    0<conditionalLaw a (Ioo l u) := by
  unfold conditionalLaw
  by_contra! h
  have hz := le_antisymm h bot_le
  have H := (withDensity_apply_eq_zero (conditional_meas a)).mp hz
  have he : {d | ENNReal.ofReal ((Ici (0:ℝ)).indicator (conditionalDensity a) d)≠0}∩Ioo l u=Ioo l u := by
    ext d
    constructor
    · exact fun hd ↦ hd.2
    · intro hd
      refine ⟨?_,hd⟩
      simp only [mem_setOf_eq,indicator_of_mem (show d∈Ici (0:ℝ) from hl.trans hd.1.le)]
      exact ENNReal.ofReal_ne_zero_iff.mpr (conditionalDensity_bound ha d).1
  rw [he] at H
  exact (isOpen_Ioo.measure_pos (μ:=(volume:Measure ℝ)) (nonempty_Ioo.mpr hu)).ne' H

open BurrSeamConfine (window window_measurable)
noncomputable def event (s : IIDSample P (conditionalLaw a)) (l u η : ℝ) (n : ℕ) : Set Ω :=
  {w | 0<n ∧ η≤empiricalMean s (window l u) n w}

theorem window_event_pos (ha : 0<a) (s : IIDSample P (conditionalLaw a)) {l u : ℝ}
    (hl : 0≤l) (hlu : l<u) :
    ∃ η>0,Tendsto (fun n ↦ P (event s l u η n)ᶜ) atTop (𝓝 0) := by
  let _ := conditionalLaw_probability ha
  have hpos : 0<∫ y,window l u y ∂conditionalLaw a := by
    unfold window
    change 0<∫ y,(Ioo l u).indicator (1:ℝ→ℝ) y ∂conditionalLaw a
    rw [integral_indicator_one measurableSet_Ioo,Measure.real]
    exact ENNReal.toReal_pos (window_pos ha hl hlu).ne' (measure_ne_top _ _)
  let η := (∫ y,window l u y ∂conditionalLaw a)/2
  refine ⟨η,half_pos hpos,?_⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0<n
    · have hm : AEMeasurable (empiricalMean s (window l u) n) P := by
        unfold empiricalMean
        exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
          (window_measurable l u).comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)
      simpa [event,hn] using nullMeasurableSet_le aemeasurable_const hm
    · simp [event,hn]
  · have hi : Integrable (window l u) (conditionalLaw a) := (integrable_const _).indicator measurableSet_Ioo
    filter_upwards [s.empiricalMean_tendsto_ae (window_measurable l u) hi] with w hw
    have hh : η<∫ y,window l u y ∂conditionalLaw a := by unfold η; linarith
    filter_upwards [hw.eventually_const_lt hh,eventually_gt_atTop (0:ℕ)] with n hn₁ hn₂
    exact ⟨hn₂,hn₁.le⟩

/-- Every bounded-power competitor enters a common compact closed
chart (including the Gompertz face), on events of probability tending
to one, and is then strictly excluded by the missing-mass gap. -/
theorem bounded_shape_loses (ha : 0<a) (s : IIDSample P (conditionalLaw a)) {B : ℝ} (hB : 0<B) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈D,q.1≤B →
        (∑ i : Fin n,PGW.closedLog (s.obs i w) q)<∑ i : Fin n,truthLog a (s.obs i w) := by
  let _ := conditionalLaw_probability ha
  obtain ⟨η,hη,hE⟩ := window_event_pos ha s (show (0:ℝ)≤1 by norm_num) (by norm_num : (1:ℝ)<2)
  let T := (∫ d,truthLog a d ∂conditionalLaw a)-1
  let J (n : ℕ) : Set Ω := {w | T≤empiricalMean s (truthLog a) n w}
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact nullMeasurableSet_le aemeasurable_const
        ((Finset.aemeasurable_fun_sum _ fun i _ ↦ ((truthLog_continuous a).measurable.comp_aemeasurable
          (s.law i).aemeasurable)).const_smul ((n:ℝ)⁻¹))
    · filter_upwards [s.empiricalMean_tendsto_ae (truthLog_continuous a).measurable (truth_integrable ha)] with w hw
      exact (hw.eventually_const_lt (by dsimp [T]; linarith)).mono fun n h ↦ h.le
  let M := log B-(|log B-T|+1)/η-1
  let C := log B-M
  have hC : 0<C := by dsimp [C,M]; linarith [div_pos (show 0 < |log B-T|+1 by positivity) hη]
  let K : Set PGW.Param := Icc (exp M) B ×ˢ
    (Icc (exp (-C-B*2)) (exp (C+B*2)*exp (exp (2*C))) ×ˢ Icc 0 (B/exp M))
  have hKD : K⊆D := fun p hp ↦
    ⟨(exp_pos _).trans_le hp.1.1,(exp_pos _).trans_le hp.2.1.1,hp.2.2.1⟩
  obtain ⟨H,hH,hH'⟩ := compact_excludes ha s (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc) : IsCompact K) hKD
  refine ⟨fun n ↦ (event s 1 2 η n∩J n)∩H n,
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hE hJ) hH,?_⟩
  intro n w hn hw q hq hb
  by_contra! hwin
  have hwin' : T≤empiricalMean s (fun d ↦ PGW.closedLog d q) n w := hw.1.2.trans
    (by
      unfold empiricalMean
      simpa only [smul_eq_mul,← Fin.sum_univ_eq_sum_range] using
        mul_le_mul_of_nonneg_left hwin (inv_nonneg.mpr (Nat.cast_nonneg n)))
  have hex : ∃ i : Fin n,s.obs i w∈Ioo (1:ℝ) 2 ∧ M+1≤PGW.closedLog (s.obs i w) q := by
    by_contra! hbad
    let U := (|log B-T|+1)/η
    have hU : 0<U := div_pos (by positivity) hη
    have hpoint (i : Fin n) : PGW.closedLog (s.obs i w) q≤log B-U*window 1 2 (s.obs i w) := by
      by_cases hi : s.obs i w∈Ioo (1:ℝ) 2
      · have H := hbad i hi
        rw [window,indicator_of_mem hi,mul_one]
        dsimp [M,U] at *
        linarith
      · rw [window,indicator_of_notMem hi,mul_zero,sub_zero]
        exact (PGW.closedLog_upper hq _).trans (log_le_log hq.1 hb)
    have hh := Finset.sum_le_sum (s:=Finset.univ) (fun i _ ↦ hpoint i)
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hh
    have hnR : (0:ℝ)<n := Nat.cast_pos.mpr hn
    have hm := mul_le_mul_of_nonneg_left hh (inv_nonneg.mpr hnR.le)
    rw [mul_sub,← mul_assoc,inv_mul_cancel₀ hnR.ne',one_mul,← mul_assoc,mul_comm (n:ℝ)⁻¹ U,mul_assoc] at hm
    have hQ : empiricalMean s (fun d ↦ PGW.closedLog d q) n w≤log B-U*empiricalMean s (window 1 2) n w := by
      simpa only [empiricalMean,smul_eq_mul,← Fin.sum_univ_eq_sum_range] using hm
    have hE' : η≤empiricalMean s (window 1 2) n w := hw.1.1.2
    have hU' := mul_le_mul_of_nonneg_left hE' hU.le
    have he : U*η=|log B-T|+1 := by dsimp [U]; field_simp [hη.ne']
    rw [he] at hU'
    linarith [le_abs_self (log B-T)]
  obtain ⟨i,hi,hM⟩ := hex
  have hbox := PGWGompertzFaceConfine.point_bound hq hb (s.obs i w) hM
  dsimp only at hbox
  have hy : |s.obs i w|≤2 := by rw [abs_of_pos (by linarith [hi.1] : 0<s.obs i w)]; exact hi.2.le
  have hK : q∈K := by
    refine ⟨hbox.1,⟨?_,?_⟩,hbox.2.2⟩
    · exact (exp_le_exp.mpr (by nlinarith [mul_le_mul_of_nonneg_left hy hB.le])).trans hbox.2.1.1
    · exact hbox.2.1.2.trans (mul_le_mul_of_nonneg_right (exp_le_exp.mpr (by nlinarith [mul_le_mul_of_nonneg_left hy hB.le])) (exp_pos _).le)
  exact (hH' n w hn hw.2 q hK).not_ge hwin

#print axioms bounded_shape_loses
end Asymptotics.LeftPGWThresholdCollar
