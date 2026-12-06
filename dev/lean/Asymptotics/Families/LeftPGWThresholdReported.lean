module
public import Asymptotics.Families.LeftPGWThresholdJoint

set_option linter.style.header false
set_option linter.unusedSectionVars false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdReported
open LeftPGWThresholdJoint LeftPGWThresholdPath LeftPGWThresholdArgmax LeftPGWThresholdProcess
open LeftPGWThresholdFitRate LeftPGWThresholdSelect LeftPGWThresholdBulk LeftPGWThresholdLinear
open LeftPGWThresholdRaceJoint LeftPGWThresholdHeatCompare LeftPGWThresholdHazard LeftPGWThresholdScore
open LeftLayerFit LeftLayerGlobal Twopiece4GedProfilePath PowerLayerExperiment LeftEWLayerJoint
open scoped LeftLayerKernel.Burr
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def bulkJoint (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) : E :=
  ((fitJoint ha s m n w).1,rootNError (fun n w ↦ rate (m.estimate n w)) a n w)

theorem bulkJoint_meas (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (n : ℕ) : AEMeasurable (bulkJoint ha s m n) P :=
  (fitJoint_meas ha s m n).fst.prodMk (((rate_meas.comp (m.measurable_estimate n)).sub_const a).const_smul (sqrt (n:ℝ))).aemeasurable

theorem bulk_joint_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (bulkJoint ha s m) atTop
      (fun z ↦ ((globalJoint z).1,(sqrt (info a))⁻¹*z.2))
      (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  let D (z : E) : E := (z.1,(sqrt (info a))⁻¹*z.2)
  have hD : Continuous D := by unfold D; fun_prop
  have H := (fitJoint_limit ha s m hm).continuous_comp hD
  have H' : TendstoInDistribution (fun n w ↦ D (fitJoint ha s m n w)) atTop
      (fun z ↦ ((globalJoint z).1,(sqrt (info a))⁻¹*z.2)) (fun _ ↦ P) LeftLayerJoint.jointLaw := H
  apply limit_of_sub_tendstoInMeasure H' (bulkJoint_meas ha s m)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hI := info_pos ha
  have h := tendstoInMeasure_iff_norm.mp (linearization ha s m hm) (ε*info a) (mul_pos hε hI)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw
  change ε≤‖bulkJoint ha s m n w-D (fitJoint ha s m n w)-0‖ at hw
  simp only [bulkJoint,D,Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,max_eq_right (norm_nonneg _)] at hw
  have he : (sqrt (info a))⁻¹*(fitJoint ha s m n w).2=(info a)⁻¹*LeftPGWThresholdLinear.normalizedScore s n w := by
    simp only [fitJoint,hazMarks]
    rw [marks_score_eq ha s hn w]
    unfold stdSampleScore LeftPGWThresholdLinear.normalizedScore
    rw [← mul_assoc,← pow_two,inv_pow,sq_sqrt hI.le]
  rw [he] at hw
  change ε*info a≤‖info a*rootNError (fun n w ↦ rate (m.estimate n w)) a n w-LeftPGWThresholdLinear.normalizedScore s n w-0‖
  rw [sub_zero,show info a*rootNError (fun n w ↦ rate (m.estimate n w)) a n w-LeftPGWThresholdLinear.normalizedScore s n w=
      info a*(rootNError (fun n w ↦ rate (m.estimate n w)) a n w-(info a)⁻¹*LeftPGWThresholdLinear.normalizedScore s n w) by
      field_simp [hI.ne'],norm_mul,Real.norm_of_nonneg hI.le]
  exact by simpa [mul_comm] using mul_le_mul_of_nonneg_left hw hI.le

noncomputable def ratio (a : ℝ) (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) :=
  rate (m.estimate n w)/a

theorem ratio_meas (a : ℝ) (m : EstimatorSequence Ω PGW.Param) (n : ℕ) :
    Measurable (ratio a m n) := (rate_meas.comp (m.measurable_estimate n)).div_const _

theorem ratio_consistent (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (ratio a m) atTop (fun _ ↦ 1) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have H := tendstoInMeasure_iff_norm.mp (fit_rate_consistent ha s m hm) (ε*a) (mul_pos hε ha)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw
  change ε≤‖ratio a m n w-1‖ at hw
  rw [ratio,show rate (m.estimate n w)/a-1=(rate (m.estimate n w)-a)/a by field_simp [ha.ne'],
    Real.norm_eq_abs,abs_div,abs_of_pos ha] at hw
  change ε*a≤‖rate (m.estimate n w)-a‖
  rw [Real.norm_eq_abs]
  exact (le_div_iff₀ ha).mp hw

noncomputable def reported (a : ℝ) (m : EstimatorSequence Ω PGW.Param) (n : ℕ) (w : Ω) : E :=
  let q := m.estimate n w
  ((((n:ℝ)*a/q.1,if q.1=0 then 0 else (n:ℝ)*q.2.2),(n:ℝ)*a*q.2.1),
    rootNError (fun n w ↦ rate (m.estimate n w)) a n w)

noncomputable def target (a : ℝ) (z : (ℕ→ℝ)×ℝ) : E :=
  let p := globalStat z.1
  (((p.1,p.1),z.1 0+p.1*p.2),(sqrt (info a))⁻¹*z.2)

theorem reported_meas (a : ℝ) (m : EstimatorSequence Ω PGW.Param) (n : ℕ) :
    AEMeasurable (reported a m n) P := by
  have hm : Measurable (m.estimate n) := m.measurable_estimate n
  refine ((((measurable_const (a:=(n:ℝ)*a)).div hm.fst).prodMk
    ((measurable_const (a:=(0:ℝ))).ite (measurableSet_eq_fun hm.fst measurable_const) (hm.snd.snd.const_mul (n:ℝ)))).prodMk
    (hm.snd.fst.const_mul ((n:ℝ)*a))).aemeasurable.prodMk ?_
  exact (((rate_meas.comp hm).sub_const _).const_smul (sqrt (n:ℝ))).aemeasurable

theorem reported_eq (ha : 0<a) {n : ℕ} (hn : 0<n) (s : IIDSample P (conditionalLaw a))
    (m : EstimatorSequence Ω PGW.Param) (w : Ω) (hf : fitEvent s m n w) :
    let p := fitCoords s m n w
    reported a m n w=(((p.1,ratio a m n w*p.1),(n:ℝ)*a*Threshold.sampleMin s n w+p.1*p.2),
      rootNError (fun n w ↦ rate (m.estimate n w)) a n w) := by
  dsimp only
  let q := m.estimate n w
  let y := data s n w
  obtain ⟨hn',hq,hL⟩ := hf
  have hM : first hn y=Threshold.sampleMin s n w := min_eq s hn w
  rcases hq with hq|hq
  · have hb : 0<q.1 := hq.1
    have h0 : (m.estimate n w).1≠0 := hb.ne'
    simp only [reported,fitCoords,ratio,rate,h0,ite_false]
    change ((((n:ℝ)*a/q.1,(n:ℝ)*q.2.2),(n:ℝ)*a*q.2.1),rootNError (fun n w ↦ rate (m.estimate n w)) a n w)=
      ((((n:ℝ)*a/q.1,q.1*q.2.2/a*((n:ℝ)*a/q.1)),(n:ℝ)*a*Threshold.sampleMin s n w+
        (n:ℝ)*a/q.1*(q.1*(q.2.1-Threshold.sampleMin s n w))),rootNError (fun n w ↦ rate (m.estimate n w)) a n w)
    have he : q.1*q.2.2/a*((n:ℝ)*a/q.1)=(n:ℝ)*q.2.2 := by field_simp [ha.ne',hb.ne']
    have hloc : (n:ℝ)*a*Threshold.sampleMin s n w+
        (n:ℝ)*a/q.1*(q.1*(q.2.1-Threshold.sampleMin s n w))=(n:ℝ)*a*q.2.1 := by
      field_simp [hb.ne']; ring
    rw [he,hloc]
  · have hb : q.1=0 := hq.1
    have hv : q.2.1=Threshold.sampleMin s n w := hq.2.1.trans hM
    simp [reported,fitCoords,ratio,rate,hb,hv,q]
    
theorem hazard_mark_error (ha : 0<a) {n : ℕ} (hn : 0<n) (s : IIDSample P (conditionalLaw a))
    (w : Ω) (hy : ∀ i : Fin n,0≤s.obs i w) {B : ℝ} (hB : 0<B)
    (hM : (n:ℝ)*Threshold.sampleMin s n w≤B) :
    |markFirst (hazMarks ha s n w)-(n:ℝ)*a*Threshold.sampleMin s n w|≤
      a^2*B^2*exp (a*B)/(n:ℝ) := by
  let y := data s n w
  let M := first hn y
  have hM' : M=Threshold.sampleMin s n w := min_eq s hn w
  have hM0 : 0≤M := by obtain ⟨i,hi⟩ := first_witness hn y; unfold M; rw [hi]; exact hy i
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hn1 : (1:ℝ)≤n := by exact_mod_cast hn
  have hM1 : M≤B/(n:ℝ) := (le_div_iff₀ hnR).mpr (by rw [hM',mul_comm]; exact hM)
  have hMB : M≤B := hM1.trans (div_le_self hB.le hn1)
  have hmark : markFirst (hazMarks ha s n w)=(n:ℝ)*a*hazard a M := by
    unfold markFirst hazMarks
    rw [dite_eq_left hn]
    change first hn (fun i ↦ (n:ℝ)*a*hazard a (y i))=_
    rw [first_scale hn _ (by positivity),first_hazard_eq ha]
  rw [hmark,← hM',← mul_sub,abs_of_nonneg (mul_nonneg (by positivity) (hazard_error ha hM0).1)]
  calc
    _ ≤ (n:ℝ)*a*(a*M^2*exp (a*M)) := mul_le_mul_of_nonneg_left (hazard_error ha hM0).2 (by positivity)
    _ ≤ (n:ℝ)*a*(a*(B/(n:ℝ))^2*exp (a*B)) := by
      gcongr

    _ = _ := by field_simp [hnR.ne']

theorem reported_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (reported a m) atTop (target a) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  have H := (bulk_joint_limit ha s m hm).prodMk_of_tendstoInMeasure_const _ _ _
    (ratio_consistent ha s m hm) (fun n ↦ (ratio_meas a m n).aemeasurable)
  let D (z : E×ℝ) : E :=
    (((z.1.1.1.1,z.2*z.1.1.1.1),z.1.1.2+z.1.1.1.1*z.1.1.1.2),z.1.2)
  have hD : Continuous D := by unfold D; fun_prop
  have H' := H.continuous_comp hD
  have H'' : TendstoInDistribution (fun n w ↦ D (bulkJoint ha s m n w,ratio a m n w)) atTop
      (target a) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
    apply H'.congr (fun n ↦ ae_of_all _ (fun _ ↦ rfl))
    apply ae_of_all
    intro z
    simp [D,target,globalJoint]
  apply limit_of_sub_tendstoInMeasure H'' (reported_meas a m)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨B,hB,hfit⟩ := fit_bounds_event ha s m hm η hη
  have hlim : Tendsto (fun n : ℕ ↦ a^2*B^2*exp (a*B)/(n:ℝ)) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).const_mul (a^2*B^2*exp (a*B))
  filter_upwards [eventually_gt_atTop (0:ℕ),hfit,hlim.eventually (Iio_mem_nhds hε)] with n hn hf hεn
  apply (measure_mono ?_).trans_lt hf
  intro w hw hgood
  obtain ⟨hf',hy,hK,hb⟩ := hgood
  obtain ⟨hk,hM,hMv⟩ := good_fit hn s m w hf' hy
  have hM' : (n:ℝ)*Threshold.sampleMin s n w≤B := by
    have hq := hf'.2.1
    have hb0 : 0≤(m.estimate n w).1 := by
      rcases hq with h|h
      · exact h.1.le
      · rw [h.1]
    rw [← min_eq s hn w]
    change (n:ℝ)*first hn (data s n w)≤B
    apply le_trans _ hb
    exact mul_le_mul_of_nonneg_left (by linarith [hMv,le_abs_self (m.estimate n w).2.1,inv_nonneg.mpr hb0]) (Nat.cast_nonneg n)
  have hErr := hazard_mark_error ha hn s w hy hB hM'
  change ε≤‖reported a m n w-D (bulkJoint ha s m n w,ratio a m n w)-0‖ at hw
  rw [reported_eq ha hn s m w hf'] at hw
  dsimp only [D,bulkJoint,fitJoint] at hw
  simp only [Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,max_eq_left (norm_nonneg _),
    max_eq_right (norm_nonneg _),Real.norm_eq_abs,add_sub_add_right_eq_sub] at hw
  have he : |(n:ℝ)*a*Threshold.sampleMin s n w-markFirst (hazMarks ha s n w)|≤
      a^2*B^2*exp (a*B)/(n:ℝ) := by rw [abs_sub_comm]; exact hErr
  have habs : 0≤|(n:ℝ)*a*Threshold.sampleMin s n w-markFirst (hazMarks ha s n w)| := abs_nonneg _
  simp only [max_eq_right habs,max_eq_left habs] at hw
  exact (not_lt_of_ge (hw.trans he)) hεn

/-- Actual globally maximizing finite-or-sharp PGW fit at a conditional
Weibull truth. Contact, width and rate are jointly reported. -/
theorem closed_fit_limit (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ m : EstimatorSequence Ω PGW.Param,Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (reported a m) atTop (target a) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  obtain ⟨m,hm⟩ := exists_closed_fit ha s
  exact ⟨m,hm,reported_limit ha s m hm⟩

#print axioms closed_fit_limit
#print axioms hazard_mark_error
#print axioms bulk_joint_limit
end Asymptotics.LeftPGWThresholdReported
