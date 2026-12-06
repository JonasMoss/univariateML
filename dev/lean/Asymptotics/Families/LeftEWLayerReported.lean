module
public import Asymptotics.Families.LeftEWLayerFit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerReported
open LeftLayerKernel LayerKernel
open scoped LeftLayerKernel.EW
open LeftEWLayerFit LeftEWLayerFitted LeftEWLayerGlobal LeftEWPowerClosedRate LeftEWPowerSelect
open LeftEWLayerJoint LeftGammaJointRace WeibullClan LeftEWPowerTight
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

/-- An O_P(1/n) discrepancy is negligible on the root-n scale. -/
theorem sqrt_negligible {f : ℕ→Ω→ℝ}
    (h : BoundedInProbability P (fun n w ↦ (n:ℝ)*f n w)) :
    TendstoInMeasure P (fun (n : ℕ) w ↦ sqrt (n:ℝ)*f n w) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := h η hη
  have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hsqrt.eventually (eventually_gt_atTop (R/ε))] with n hnR hn hlarge
  apply (measure_mono ?_).trans_lt hnR
  intro w hw
  change ε≤‖sqrt (n:ℝ)*f n w-0‖ at hw
  change R<‖(n:ℝ)*f n w‖
  rw [sub_zero] at hw
  rw [show (n:ℝ)*f n w=sqrt (n:ℝ)*(sqrt (n:ℝ)*f n w) by
    rw [← mul_assoc,← pow_two,sq_sqrt (Nat.cast_nonneg _)],norm_mul,Real.norm_of_nonneg (sqrt_nonneg _)]
  exact ((div_lt_iff₀ hε).mp hlarge).trans_le (mul_le_mul_of_nonneg_left hw (sqrt_nonneg _))

theorem markFirst_eq (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) (w : Ω) :
    markFirst (LeftGammaRace.marks s n w)=(n:ℝ)*a*Threshold.sampleMin s n w := by
  have H := LeftGammaRace.contact_sample hn ha s w
  simp only [LeftGammaRace.contact] at H
  have hD : 0<(n:ℝ)*a := mul_pos (Nat.cast_pos.mpr hn) ha
  have he := (div_eq_iff hD.ne').mp H
  simp only [markFirst,dite_eq_left hn]
  change -Twopiece4GedProfilePath.first hn (LeftGammaRace.marks s n w) =
    -Threshold.sampleMin s n w*((n:ℝ)*a) at he
  linarith

noncomputable def reported (a : ℝ) (m : EstimatorSequence Ω ExpWeibull.Param)
    (n : ℕ) (w : Ω) : ((ℝ×ℝ)×ℝ)×ℝ :=
  let q := m.estimate n w
  ((((n:ℝ)*a/q.1,if q.1=0 then 0 else (n:ℝ)*q.2.2),(n:ℝ)*a*q.2.1),
    rootNError (fun n w ↦ rate (m.estimate n w)) a n w)

noncomputable def target (a : ℝ) (z : (ℕ→ℝ)×ℝ) : ((ℝ×ℝ)×ℝ)×ℝ :=
  let p := globalStat z.1
  (((p.1,p.1),-z.1 0-p.1*p.2),-a*z.2)

theorem reported_meas (a : ℝ) (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) :
    AEMeasurable (reported a m n) P := by
  have hm : Measurable (m.estimate n) := m.measurable_estimate n
  refine ((((measurable_const (a:=(n:ℝ)*a)).div hm.fst).prodMk
    ((measurable_const (a:=(0:ℝ))).ite (measurableSet_eq_fun hm.fst measurable_const) (hm.snd.snd.const_mul (n:ℝ)))).prodMk
    (hm.snd.fst.const_mul ((n:ℝ)*a))).aemeasurable.prodMk ?_
  exact (((rate_measurable.comp hm).sub_const _).const_mul _).aemeasurable

theorem sharp_score_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ ((fitJoint s m n w).1,rootNError (Threshold.exponentialShape s) a n w))
      atTop (fun z ↦ ((globalJoint z).1,-a*z.2)) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  let h := fitJoint_limit ha s m hm
  let B := Threshold.exponentialShape s
  have hB (n : ℕ) : AEMeasurable (B n) P :=
    (((Finset.aemeasurable_fun_sum _ fun i _ ↦ (s.law i).aemeasurable).const_mul
      (n:ℝ)⁻¹).sub (Threshold.aemeasurable_sampleMin s n)).inv
  let _ := isProbabilityMeasure_expMeasure ha
  have ht := sqrt_negligible (f:=Threshold.sampleMin s) (boundedInProbability_of_limit (Threshold.exponential_min_limit ha s))
  have htM (n : ℕ) : AEMeasurable (fun w ↦ sqrt (n:ℝ)*Threshold.sampleMin s n w) P :=
    (Threshold.aemeasurable_sampleMin s n).const_mul _
  have h1 := h.prodMk_of_tendstoInMeasure_const _ _ _ (LeftGammaRace.sharp_consistent ha s) hB
  have h2 := h1.prodMk_of_tendstoInMeasure_const _ _ _ ht htM
  let D (z : ((((ℝ×ℝ)×ℝ)×ℝ)×ℝ)×ℝ) :=
    (z.1.1.1,-z.1.2*(z.1.1.2-a*z.2))
  have hc : Continuous D := by unfold D; fun_prop
  have H := h2.continuous_comp hc
  apply limit_of_sub_tendstoInMeasure (H.congr (fun n ↦ ae_of_all _ fun _ ↦ rfl)
    (ae_of_all _ fun z ↦ by simp [D,globalJoint]))
  · intro n
    apply (fitJoint_meas s m n).fst.prodMk
    exact ((hB n).sub_const a).const_smul (sqrt (n:ℝ))
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hb := tendstoInMeasure_iff_norm.mp (LeftGammaRace.sharp_consistent ha s) a ha
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hb
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw
  by_contra! hbad
  have hB0 : B n w≠0 := by
    intro he
    have H : ‖B n w-a‖<a := lt_of_not_ge hbad
    rw [he,zero_sub,norm_neg,Real.norm_of_nonneg ha.le] at H
    exact (lt_irrefl a) H
  have hgap : Threshold.exponentialGapMean s n w≠0 := fun he ↦ hB0 (by simp [B,Threshold.exponentialShape,he])
  have he : -B n w*(unitBulk s n w-a*(sqrt (n:ℝ)*Threshold.sampleMin s n w))=
      rootNError B a n w := by
    rw [unitBulk_eq ha s n w]
    unfold rootNError B Threshold.exponentialShape
    simp only [smul_eq_mul]
    have hD : empiricalMean s id n w-Threshold.sampleMin s n w=Threshold.exponentialGapMean s n w := rfl
    field_simp [ha.ne',hgap]
    unfold Threshold.exponentialGapMean at *
    ring
  change ε≤‖((fitJoint s m n w).1,rootNError B a n w)-
    D (((fitJoint s m n w),B n w),sqrt (n:ℝ)*Threshold.sampleMin s n w)-0‖ at hw
  have hE : D ((fitJoint s m n w,B n w),sqrt (n:ℝ)*Threshold.sampleMin s n w)=
      ((fitJoint s m n w).1,rootNError B a n w) := Prod.ext rfl he
  rw [hE,sub_self,sub_zero,norm_zero] at hw
  linarith

theorem fitted_score_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ ((fitJoint s m n w).1,
      rootNError (fun n w ↦ rate (m.estimate n w)) a n w))
      atTop (fun z ↦ ((globalJoint z).1,-a*z.2)) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  apply limit_of_sub_tendstoInMeasure (sharp_score_limit ha s m hm)
  · intro n
    exact (fitJoint_meas s m n).fst.prodMk
      (((rate_measurable.comp (m.measurable_estimate n)).sub_const a).const_smul (sqrt (n:ℝ))).aemeasurable
  have h := sqrt_negligible (closed_difference_rate ha s m hm)
  rw [tendstoInMeasure_iff_norm] at h ⊢
  intro ε hε
  apply (h ε hε).congr
  intro n
  congr 1
  ext w
  simp only [mem_setOf_eq,Prod.mk_sub_mk,sub_self,sub_zero,Prod.norm_def,norm_zero,max_eq_right (norm_nonneg _)]
  change ε≤‖sqrt (n:ℝ)*(rate (m.estimate n w)-Threshold.exponentialShape s n w)‖ ↔ _
  rw [show rootNError (fun n w ↦ rate (m.estimate n w)) a n w-
      rootNError (Threshold.exponentialShape s) a n w=
      sqrt (n:ℝ)*(rate (m.estimate n w)-Threshold.exponentialShape s n w) by
        unfold rootNError; simp only [smul_eq_mul]; ring]

theorem reported_eq (ha : 0<a) {n : ℕ} (hn : 0<n) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param) (w : Ω) (hf : fitEvent s m n w) :
    let p := fitCoords s m n w
    reported a m n w=(((p.1,ratio m a n w*p.1),
      -markFirst (LeftGammaRace.marks s n w)-p.1*p.2),
      rootNError (fun n w ↦ rate (m.estimate n w)) a n w) := by
  dsimp only
  let q := m.estimate n w
  let y := data s n w
  have hM : contact y= -Threshold.sampleMin s n w := LeftEWPowerBulk.sample_contact ha s hn w
  have hfirst := markFirst_eq ha s hn w
  rcases hf.1 with hq|hq
  · have hb : q.1≠0 := hq.1.ne'
    simp only [reported,fitCoords,ratio,rate,hq.1.ne',ite_eq_right]
    change ((((n:ℝ)*a/q.1,(n:ℝ)*q.2.2),(n:ℝ)*a*q.2.1),_)=
      ((((n:ℝ)*a/q.1,(q.1*q.2.2/a)*((n:ℝ)*a/q.1)),
        -markFirst (LeftGammaRace.marks s n w)-((n:ℝ)*a/q.1)*(q.1*(contact y-q.2.1))),_)
    refine Prod.ext (Prod.ext (Prod.ext rfl ?_) ?_) rfl
    · field_simp [ha.ne',hb]
    · rw [hfirst,hM]
      field_simp [hb]
      ring
  · have hV : q.2.1=contact y := hq.2.1
    simp only [reported,fitCoords,ratio,rate,hq.1,ite_eq_left,div_zero,mul_zero]
    refine Prod.ext (Prod.ext rfl ?_) rfl
    change (n:ℝ)*a*q.2.1= -markFirst (LeftGammaRace.marks s n w)-0
    rw [hfirst,hV,hM]
    ring

/-- Physical inverse exponent, small shape, endpoint and bulk rate
of the all-free EW closed estimator at a power truth. -/
theorem reported_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (reported a m) atTop (target a) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  have h := fitted_score_limit ha s m hm
  have H := h.prodMk_of_tendstoInMeasure_const _ _ _ (ratio_consistent ha s m hm)
    (fun n ↦ (ratio_meas m a n).aemeasurable)
  let D (z : (((ℝ×ℝ)×ℝ)×ℝ)×ℝ) :=
    (((z.1.1.1.1,z.2*z.1.1.1.1),-z.1.1.2-z.1.1.1.1*z.1.1.1.2),z.1.2)
  have hD : Continuous D := by unfold D; fun_prop
  have hJ : TendstoInDistribution (fun n w ↦ D (((fitJoint s m n w).1,
      rootNError (fun n w ↦ rate (m.estimate n w)) a n w),ratio m a n w))
      atTop (target a) (fun _ ↦ P) LeftLayerJoint.jointLaw :=
    (H.continuous_comp hD).congr (fun n ↦ ae_of_all _ fun _ ↦ rfl)
    (ae_of_all _ fun z ↦ by simp [D,target,globalJoint])
  apply limit_of_sub_tendstoInMeasure hJ (reported_meas a m)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hf
  have he : reported a m n w=
      D ((((fitJoint s m n w).1,rootNError (fun n w ↦ rate (m.estimate n w)) a n w)),ratio m a n w) :=
    reported_eq ha hn s m w hf
  change ε≤‖reported a m n w-D ((((fitJoint s m n w).1,
    rootNError (fun n w ↦ rate (m.estimate n w)) a n w)),ratio m a n w)-0‖ at hw
  rw [← he,sub_self,sub_zero,norm_zero] at hw
  linarith

theorem closed_fit_limit (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω ExpWeibull.Param,
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      TendstoInDistribution (reported a m) atTop (target a) (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  obtain ⟨m,hm⟩ := exists_closed_fit ha s
  exact ⟨m,hm,reported_limit ha s m hm⟩

#print axioms closed_fit_limit
#print axioms reported_limit
#print axioms sharp_score_limit
end Asymptotics.LeftEWLayerReported
