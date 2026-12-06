module

public import Asymptotics.Families.LeftGammaJointRace
public import Asymptotics.Families.LeftGammaClosure
public import Asymptotics.Families.LeftGammaSelect

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftGammaJointFit
open LeftGammaRace LeftGammaJointRace LeftGammaClosure
open Twopiece4GedPathLaw Twopiece4GedGlobalPoisson Twopiece4GedProfilePath Twopiece4UniformSoftmin
open Twopiece4GedHeldArgmax (encode encode_continuous decode decode_measurable decode_continuousAt encode_abs decode_encode augment augment_continuous augment_max augment_unique)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem fitted_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (fun n w ↦ (fittedPath R s m n w,unitBulk s n w))
      atTop (target R hR) (fun _ ↦ P) jointLaw := by
  have hM (n : ℕ) : AEMeasurable (fun w ↦ (m.estimate n w).1/a) P :=
    ((m.measurable_estimate n).fst.div_const _).aemeasurable
  let E := C(Icc (0:ℝ) R,ℝ)
  let F (x : (E×ℝ)×ℝ) := (x.2 • x.1.1,x.1.2)
  have hF : Continuous F := (continuous_snd.smul continuous_fst.fst).prodMk continuous_fst.snd
  have hC := (sample_joint ha s hR).continuous_comp_prodMk_of_tendstoInMeasure_const
    hF (ratio_consistent ha s m hm) hM
  let D (n : ℕ) (w : Ω) := (driftPath R n ((m.estimate n w).1/a), (0:ℝ))
  have hD : TendstoInMeasure P D atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at ⊢
    intro ε hε
    have H := tendstoInMeasure_iff_norm.mp (drift_vanishes ha s m hm hR) ε hε
    simpa [D,Prod.norm_def] using H
  have hJ := hC.add_of_tendstoInMeasure_const hD
    (fun n ↦ ((driftPath_measurable R n).comp_aemeasurable (hM n)).prodMk aemeasurable_const)
  exact hJ.congr (fun n ↦ ae_of_all _ fun w ↦ by simp [F,D,fittedPath])
    (ae_of_all _ fun z ↦ by simp [F,target])

section Compact
variable {R : ℝ}
local notation "T" => Icc (0:ℝ) R
local notation "J" => Icc (-1:ℝ) 1

/-- Append the bounded encoding of the bulk score to the existing
attained-value augmentation. The penalty changes neither fitted width
nor attained criterion; it merely records the extra mark. -/
noncomputable def augmentBulk (z : C(T,ℝ)×ℝ) : C((T×J)×J,ℝ) :=
  ⟨fun q ↦ augment z.1 q.1-((q.2:ℝ)-(encode z.2:ℝ))^2,by
    exact ((augment z.1).continuous.comp continuous_fst).sub
      (((continuous_subtype_val.comp continuous_snd).sub continuous_const).pow 2)⟩

theorem augmentBulk_continuous : Continuous (augmentBulk (R:=R)) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  have h : Continuous (fun q : (C(T,ℝ)×ℝ)×((T×J)×J) ↦ augment q.1.1 q.2.1) :=
    continuous_eval.comp ((augment_continuous.comp continuous_fst.fst).prodMk continuous_snd.fst)
  exact h.sub (((continuous_subtype_val.comp continuous_snd.snd).sub
    (continuous_subtype_val.comp (encode_continuous.comp continuous_fst.snd))).pow 2)

theorem augmentBulk_max (f : C(T,ℝ)) (v : ℝ) (t : T) (ht : IsMaxOn f univ t) :
    IsMaxOn (augmentBulk (f,v)) univ ((t,encode (f t)),encode v) := by
  intro q _
  have h := augment_max f t ht (mem_univ q.1)
  change augment f q.1≤augment f (t,encode (f t)) at h
  change augment f q.1-((q.2:ℝ)-(encode v:ℝ))^2≤augment f (t,encode (f t))-((encode v:ℝ)-(encode v:ℝ))^2
  nlinarith [sq_nonneg ((q.2:ℝ)-(encode v:ℝ))]

theorem augmentBulk_unique (f : C(T,ℝ)) (v : ℝ) (t : T) (ht : IsMaxOn f univ t)
    (hu : ∀ u : T,IsMaxOn f univ u→u=t) (q : (T×J)×J)
    (hq : IsMaxOn (augmentBulk (f,v)) univ q) :
    q=((t,encode (f t)),encode v) := by
  have h := hq (mem_univ ((t,encode (f t)),encode v))
  change augment f (t,encode (f t))-((encode v:ℝ)-(encode v:ℝ))^2≤
    augment f q.1-((q.2:ℝ)-(encode v:ℝ))^2 at h
  have h1 := augment_max f t ht (mem_univ q.1)
  change augment f q.1≤augment f (t,encode (f t)) at h1
  have he : augment f q.1=augment f (t,encode (f t)) := by nlinarith [sq_nonneg ((q.2:ℝ)-(encode v:ℝ))]
  have hm : IsMaxOn (augment f) univ q.1 := fun u hu ↦ by
    change augment f u≤augment f q.1
    rw [he]
    exact augment_max f t ht hu
  refine Prod.ext (augment_unique f t ht hu q.1 hm) (Subtype.ext ?_)
  change (q.2:ℝ)=encode v
  nlinarith

theorem window_joint (ha0 : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hR : 0<R) :
    TendstoInDistribution (fun n w ↦ (windowFitTuple R hR s m n w,unitBulk s n w))
      atTop (fun z : Z×ℝ ↦ (windowStat R z.1,z.2)) (fun _ ↦ P) jointLaw := by
  let F := fittedPath R s m
  let G := poissonPath R hR
  let a := windowShape R hR s m
  let b (z : Z) := selector R hR (G z)
  let A (n : ℕ) (w : Ω) : (T×J)×J :=
    ((a n w,encode (F n w (a n w))),encode (unitBulk s n w))
  let B (z : Z×ℝ) : (T×J)×J :=
    ((b z.1,encode (G z.1 (b z.1))),encode z.2)
  have hF := fitted_joint ha0 s m hfit hR
  have ha n := windowShape_measurable R hR s m n
  have hb : Measurable b := (selector_measurable R hR).comp (poissonPath_measurable R hR)
  have hA (n : ℕ) : AEMeasurable (A n) P :=
    ((ha n).prodMk (encode_continuous.measurable.comp_aemeasurable
      (continuous_eval.measurable.comp_aemeasurable ((fittedPath_aemeasurable R s m n).prodMk (ha n))))).prodMk
      (encode_continuous.measurable.comp_aemeasurable (measurable_snd.comp_aemeasurable (hF.forall_aemeasurable n)))
  have hB : AEMeasurable B jointLaw :=
    (((hb.prodMk (encode_continuous.measurable.comp
      (continuous_eval.measurable.comp ((poissonPath_measurable R hR).prodMk hb)))).comp measurable_fst).prodMk
      (encode_continuous.measurable.comp measurable_snd)).aemeasurable
  have hmax : Tendsto (fun n ↦ P {w | ¬IsMaxOn (augmentBulk (F n w,unitBulk s n w)) univ (A n w)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact measure_mono (fun w hw hf ↦ hw (augmentBulk_max (F n w) _ (a n w) (windowShape_max ha0 R hR s m hn w hf)))
  have hp : ∀ᵐ z ∂jointLaw,∀ t u : T,IsMaxOn (G z.1) univ t→IsMaxOn (G z.1) univ u→t=u := by
    apply ae_of_ae_map (f:=Prod.fst) (μ:=jointLaw) (p:=fun z ↦ ∀ t u : T,IsMaxOn (G z) univ t→IsMaxOn (G z) univ u→t=u) measurable_fst.aemeasurable
    simpa [jointLaw,law,G] using poissonPath_unique R hR
  have hu : ∀ᵐ z ∂jointLaw,∀ t : (T×J)×J,IsMaxOn (augmentBulk (target R hR z)) univ t→t=B z := by
    filter_upwards [hp] with z hz t ht
    exact augmentBulk_unique (G z.1) z.2 (b z.1) (selector_max R hR _) (fun u hu ↦ hz u _ hu (selector_max R hR _)) t ht
  have h := RateupArgmax.compact_argmax_limit _ _ A B hA hB
    (hF.continuous_comp augmentBulk_continuous) hmax hu
  let D (q : (T×J)×J) := (((q.1.1:ℝ),(eulerMascheroniConstant-1)*(q.1.1:ℝ)-decode q.1.2),decode q.2)
  have hD : Measurable D := ((measurable_subtype_coe.comp measurable_fst.fst).prodMk
    ((measurable_const.mul (measurable_subtype_coe.comp measurable_fst.fst)).sub
      (decode_measurable.comp (measurable_subtype_coe.comp measurable_fst.snd)))).prodMk
      (decode_measurable.comp (measurable_subtype_coe.comp measurable_snd))
  have hcont : ∀ᵐ z ∂jointLaw,ContinuousAt D (B z) := by
    apply ae_of_all
    intro z
    have h1 : Continuous (fun q : (T×J)×J ↦ (q.1.1:ℝ)) := continuous_subtype_val.comp continuous_fst.fst
    have h2 : Continuous (fun q : (T×J)×J ↦ (q.1.2:ℝ)) := continuous_subtype_val.comp continuous_fst.snd
    have h3 : Continuous (fun q : (T×J)×J ↦ (q.2:ℝ)) := continuous_subtype_val.comp continuous_snd
    have hd : ContinuousAt (fun q : (T×J)×J ↦ decode q.1.2) (B z) :=
      (decode_continuousAt (encode_abs (G z.1 (b z.1)))).comp' (f:=fun q : (T×J)×J ↦ (q.1.2:ℝ)) (x:=B z) h2.continuousAt
    have hd2 : ContinuousAt (fun q : (T×J)×J ↦ decode q.2) (B z) :=
      (decode_continuousAt (encode_abs z.2)).comp' (f:=fun q : (T×J)×J ↦ (q.2:ℝ)) (x:=B z) h3.continuousAt
    exact (h1.continuousAt.prodMk ((h1.continuousAt.const_mul _).sub hd)).prodMk hd2
  apply (h.comp_of_ae_continuousAt_eval hD hcont).congr
  · intro n
    apply ae_of_all
    intro w
    simp [D,A,windowFitTuple,decode_encode,F,a]
  · apply ae_of_all
    intro z
    simp [D,B,b,G,windowStat,hR,windowTuple,decode_encode]

end Compact
#print axioms window_joint

noncomputable def globalJoint (z : Z×ℝ) := (globalTuple z.1,z.2)

theorem globalJoint_meas : AEMeasurable globalJoint jointLaw := by
  have h : AEMeasurable (fun z : Z×ℝ ↦ globalTuple z.1) jointLaw :=
    by
      change AEMeasurable (globalTuple ∘ Prod.fst) jointLaw
      exact AEMeasurable.comp_measurable (μ:=jointLaw) (by simpa [jointLaw] using globalTuple_aemeasurable) measurable_fst
  exact h.prodMk measurable_snd.aemeasurable

theorem windowJoint_limit :
    TendstoInDistribution (fun R (z : Z×ℝ) ↦ (windowStat R z.1,z.2))
      atTop globalJoint (fun _ ↦ jointLaw) jointLaw := by
  have h : ∀ᵐ z ∂jointLaw,∀ᶠ R : ℝ in atTop,windowStat R z.1=globalTuple z.1 :=
    ae_of_ae_map (f:=Prod.fst) (μ:=jointLaw) (p:=fun z ↦ ∀ᶠ R : ℝ in atTop,windowStat R z=globalTuple z)
      measurable_fst.aemeasurable (by simpa [jointLaw] using windowStat_ae_eventually)
  apply tendstoInDistribution_of_ae_tendsto
    (fun R ↦ (((windowStat_measurable R).comp measurable_fst).prodMk measurable_snd).aemeasurable)
    globalJoint_meas
  filter_upwards [h] with z hz
  have H : Tendsto (fun _ : ℝ ↦ globalJoint z) atTop (𝓝 (globalJoint z)) := tendsto_const_nhds
  apply H.congr'
  filter_upwards [hz] with R h
  exact Prod.ext h.symm rfl

theorem fittedTuple_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ (fittedTuple s m n w,unitBulk s n w))
      atTop globalJoint (fun _ ↦ P) jointLaw := by
  let Y (R : ℝ) (n : ℕ) (w : Ω) : (ℝ×ℝ)×ℝ := by
    classical
    exact (if hR : 0<R then windowFitTuple R hR s m n w else (0,0),unitBulk s n w)
  let Q (R : ℝ) : ProbabilityMeasure ((ℝ×ℝ)×ℝ) :=
    ⟨jointLaw.map (fun z : Z×ℝ ↦ (windowStat R z.1,z.2)),
      (Measure.isProbabilityMeasure_map_iff (((windowStat_measurable R).comp measurable_fst).prodMk measurable_snd).aemeasurable).2 inferInstance⟩
  let L : ProbabilityMeasure ((ℝ×ℝ)×ℝ) :=
    ⟨jointLaw.map globalJoint,(Measure.isProbabilityMeasure_map_iff globalJoint_meas).2 inferInstance⟩
  have hY (R : ℝ) (hR : 0<R) : TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure ((ℝ×ℝ)×ℝ)) := by
    have h := window_joint ha s m hfit hR
    have hEq : Y R=fun n w ↦ (windowFitTuple R hR s m n w,unitBulk s n w) := by funext n w; simp [Y,hR]
    rw [hEq]
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    simp only [Measure.map_id,Q,ProbabilityMeasure.coe_mk]
    exact h.tendsto
  have hQL : Tendsto Q atTop (𝓝 L) := windowJoint_limit.tendsto
  let X := fun n w ↦ (fittedTuple s m n w,unitBulk s n w)
  have happrox : ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | X n w≠Y R n w}≤ENNReal.ofReal ε := by
    intro ε hε
    let η := ENNReal.ofReal ε/2
    have hη : 0<η := ENNReal.div_pos (ENNReal.ofReal_pos.mpr hε).ne' (by norm_num)
    obtain ⟨B,hB,hprob⟩ := width_tight ha s m hfit η hη
    filter_upwards [eventually_gt_atTop B] with R hR
    have hRp : 0<R := hB.trans_lt hR
    filter_upwards [eventually_gt_atTop (0:ℕ),hprob,hfit.eventually (Iio_mem_nhds hη)] with n hn htail hnF
    let F := {w | ¬fitEvent s m n w}
    let A := {w | B<‖(m.estimate n w).2‖}
    have hsub : {w | X n w≠Y R n w}⊆A∪F := by
      intro w hw
      by_contra! hbad
      have hfitw : fitEvent s m n w := not_not.mp (fun h ↦ hbad (Or.inr h))
      have ht := (hfitw hn).1
      have hR' : (m.estimate n w).2≤R := by
        have hh : ‖(m.estimate n w).2‖≤B := le_of_not_gt fun h ↦ hbad (Or.inl h)
        rw [Real.norm_eq_abs,abs_of_nonneg ht.2] at hh
        exact hh.trans hR.le
      have he : (m.estimate n w).2∈Icc (0:ℝ) R := ⟨ht.2,hR'⟩
      apply hw
      simp only [X,fittedTuple,hn,dite_eq_left,Y,hRp,windowFitTuple,windowShape,he,Subtype.coe_mk]
      rw [fittedPath_eval R s m hn w (div_pos ht.1 ha) ⟨(m.estimate n w).2,he⟩]
    have hh : P (A∪F)<η+η := (measure_union_le _ _).trans_lt (ENNReal.add_lt_add htail hnF)
    have he : η+η=ENNReal.ofReal ε := by rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
    exact (measure_mono hsub).trans (hh.le.trans_eq he)
  have h := RateupMarkedArgmax.window_transfer X
    (fun n ↦ (fittedTuple_measurable s m n).prodMk ((markBulk_meas n).comp_aemeasurable (marks_measurable s n)))
    Y Q L hY hQL happrox
  refine ⟨h.forall_aemeasurable,globalJoint_meas,?_⟩
  simpa only [Measure.map_id,L,ProbabilityMeasure.coe_mk] using h.tendsto

#print axioms fittedTuple_joint

/-- Joint physical width, physical endpoint and unit-rate bulk score.
The limit has the Poisson edge experiment independent of the normal
bulk. -/
theorem endpoint_width_joint (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ (((m.estimate n w).2,endpointEstimate s m n w),unitBulk s n w))
      atTop globalJoint (fun _ ↦ P) jointLaw := by
  let c (n : ℕ) (w : Ω) := (m.estimate n w).1/a
  let g (n : ℕ) (w : Ω) := gammaError n (c n w*(m.estimate n w).2)
  have hc (n : ℕ) : AEMeasurable (c n) P := ((m.measurable_estimate n).fst.div_const _).aemeasurable
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (gammaError_measurable n).comp_aemeasurable ((hc n).mul (m.measurable_estimate n).snd.aemeasurable)
  have h := fittedTuple_joint ha s m hm
  have h1 := h.prodMk_of_tendstoInMeasure_const _ _ _ (ratio_consistent ha s m hm) hc
  have h2 := h1.prodMk_of_tendstoInMeasure_const _ _ _ (gammaError_vanishes ha s m hm) hg
  let f (z : (((ℝ×ℝ)×ℝ)×ℝ)×ℝ) :=
    ((z.1.1.1.1,(z.1.1.1.2+z.2+(z.1.2-1)*z.1.1.1.1*(eulerMascheroniConstant-1))/z.1.2),z.1.1.2)
  have hf : Measurable f := by unfold f; fun_prop
  have hcont : ∀ᵐ z ∂jointLaw, ContinuousAt f ((globalJoint z,1),0) := by
    apply ae_of_all
    intro z
    unfold f
    fun_prop (disch := norm_num)
  have h3 := h2.comp_of_ae_continuousAt_eval hf hcont
  have h4 : TendstoInDistribution (fun n w ↦ f (((fittedTuple s m n w,unitBulk s n w),c n w),g n w))
      atTop globalJoint (fun _ ↦ P) jointLaw := by
    apply h3.congr (fun n ↦ ae_of_all _ fun _ ↦ rfl)
    exact ae_of_all _ fun z ↦ by simp [f,globalJoint]
  apply limit_of_sub_tendstoInMeasure h4
  · intro n
    exact ((m.measurable_estimate n).snd.aemeasurable.prodMk (endpointEstimate_measurable s m n)).prodMk ((markBulk_meas n).comp_aemeasurable (marks_measurable s n))
  · rw [tendstoInMeasure_iff_norm]
    intro e he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw hf'
    have hq := (hf' hn).1
    let q := m.estimate n w
    have hA : 0<q.1 := hq.1
    have hcc : 0<c n w := div_pos hA ha
    have H := endpoint_relation hn ha (fun i : Fin n ↦ s.obs i w) hq
    have heq : f (((fittedTuple s m n w,unitBulk s n w),c n w),g n w)=((q.2,endpointEstimate s m n w),unitBulk s n w) := by
      simp only [f,fittedTuple,hn,dite_eq_left,endpointEstimate,c,g,gammaError]
      refine Prod.ext ?_ rfl
      refine Prod.ext rfl ?_
      apply (div_eq_iff hcc.ne').mpr
      change (eulerMascheroniConstant-1)*q.2-localCriterion hn (marks s n w) (q.1/a) q.2+
          (gammaTerm n (q.1/a*q.2)-q.1/a*q.2*eulerMascheroniConstant)+
          (q.1/a-1)*q.2*(eulerMascheroniConstant-1)=_ 
      change q.1/a*scaledEndpoint hn a (fun i : Fin n ↦ s.obs i w) q=_
        at H
      change q.1/a*scaledEndpoint hn a (fun i : Fin n ↦ s.obs i w) q=gammaTerm n (q.1/a*q.2)-q.1/a*q.2-localCriterion hn (marks s n w) (q.1/a) q.2 at H
      linear_combination -H
    change e≤‖((q.2,endpointEstimate s m n w),unitBulk s n w)-f (((fittedTuple s m n w,unitBulk s n w),c n w),g n w)-0‖ at hw
    rw [heq,sub_self,sub_zero,norm_zero] at hw
    linarith

#print axioms endpoint_width_joint

/-- The all-free estimator limit in physical coordinates. The bulk
rate has variance a² and is independent of both Poisson coordinates. -/
theorem full_joint_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n w ↦ (((m.estimate n w).2,endpointEstimate s m n w),
        rootNError (fun n w ↦ (m.estimate n w).1) a n w))
      atTop (fun z : Z×ℝ ↦ (globalTuple z.1,-a*z.2)) (fun _ ↦ P) jointLaw := by
  let E (n : ℕ) (w : Ω) := ((m.estimate n w).2,endpointEstimate s m n w)
  let B (n : ℕ) (w : Ω) := a*rootNError (fun n w ↦ (m.estimate n w).1⁻¹) a⁻¹ n w
  have hE (n : ℕ) : AEMeasurable (E n) P :=
    (m.measurable_estimate n).snd.aemeasurable.prodMk (endpointEstimate_measurable s m n)
  have hB (n : ℕ) : AEMeasurable (B n) P :=
    (((m.measurable_estimate n).fst.inv.sub_const _).const_mul _ |>.const_mul a).aemeasurable
  have H := endpoint_width_joint ha s m hm
  have H' : TendstoInDistribution (fun n w ↦ (E n w,B n w)) atTop globalJoint (fun _ ↦ P) jointLaw := by
    apply limit_of_sub_tendstoInMeasure H (fun n ↦ (hE n).prodMk (hB n))
    have h := bulk_inverse_negligible ha s m hm
    rw [tendstoInMeasure_iff_norm] at h ⊢
    intro ε hε
    have h' := h (ε/a) (by positivity)
    apply h'.congr
    intro n
    congr 1
    ext w
    change ε/a≤‖sqrt (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)-0‖ ↔
      ε≤‖(E n w,B n w)-(E n w,unitBulk s n w)-0‖
    rw [sub_zero,sub_zero,Prod.sub_def,sub_self,Prod.norm_def,norm_zero,max_eq_right (norm_nonneg _)]
    rw [unitBulk_eq ha s n w]
    unfold B rootNError
    simp only [smul_eq_mul]
    rw [← mul_sub]
    have hh : (sqrt (n:ℝ)*((m.estimate n w).1⁻¹-a⁻¹)-
      sqrt (n:ℝ)*(empiricalMean s id n w-a⁻¹)) =
        sqrt (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w) := by ring
    rw [hh,norm_mul a,Real.norm_of_nonneg ha.le]
    rw [div_le_iff₀ ha,mul_comm]
  have hR := H'.prodMk_of_tendstoInMeasure_const _ _ _ (rate_consistent ha s m hm)
    (fun n ↦ (m.measurable_estimate n).fst.aemeasurable)
  let f (z : ((ℝ×ℝ)×ℝ)×ℝ) := (z.1.1,-z.2*z.1.2)
  have hf : Continuous f := by unfold f; fun_prop
  have hJ := hR.continuous_comp hf
  apply limit_of_sub_tendstoInMeasure hJ
  · intro n
    exact (hE n).prodMk (((m.measurable_estimate n).fst.sub_const a).const_mul _).aemeasurable
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hfit
  have hA : 0<(m.estimate n w).1 := (hfit hn).1.1
  have hEq : - (m.estimate n w).1*B n w =
      rootNError (fun n w ↦ (m.estimate n w).1) a n w := by
    unfold B rootNError
    simp only [smul_eq_mul]
    field_simp [ha.ne',hA.ne']
    ring
  change ε≤‖(E n w,rootNError (fun n w ↦ (m.estimate n w).1) a n w)-
    f ((E n w,B n w),(m.estimate n w).1)-0‖ at hw
  rw [show f ((E n w,B n w),(m.estimate n w).1)=(E n w,rootNError (fun n w ↦ (m.estimate n w).1) a n w) from Prod.ext rfl hEq,sub_self,sub_zero,norm_zero] at hw
  linarith

#print axioms full_joint_limit

/-- Both signed exponential boundaries have a measurable closed MLE
selection, with a supremum of the entire finite generalized gamma
likelihood on an event of probability tending to one, and the joint
Poisson/Gaussian law. ε=1 gives power and ε=-1 gives Pareto. -/
theorem signed_closed_fit_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (μ ε : ℝ) (hε : ε=1∨ε= -1) :
    ∃ m : EstimatorSequence Ω (ℝ×ℝ),
      Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      (∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
        ∀ n w (hn : 0<n), w∈G n →
        IsLUB ((fun p : GenGamma.Parameter ↦ ∑ i : Fin n, GenGamma.logDensity (μ-ε*s.obs i w) p) ''
          GenGamma.domain) (profiled hn a (fun i : Fin n ↦ s.obs i w) (m.estimate n w))) ∧
      TendstoInDistribution (fun n w ↦ (((m.estimate n w).2,endpointEstimate s m n w),
        rootNError (fun n w ↦ (m.estimate n w).1) a n w))
        atTop (fun z : Z×ℝ ↦ (globalTuple z.1,-a*z.2)) (fun _ ↦ P) jointLaw ∧
      TendstoInDistribution (fun n w ↦ hardBranch (m.estimate n w).2)
        atTop (fun z ↦ hardBranch (globalShape z)) (fun _ ↦ P) law := by
  obtain ⟨m,hm⟩ := LeftGammaSelect.exists_closed_fit ha s
  obtain ⟨G,hG,hb⟩ := global_finite_comparison ha s
  refine ⟨m,hm,?_,full_joint_limit ha s m hm,hardBranch_limit ha s m hm⟩
  let F (n : ℕ) := {w | fitEvent s m n w}
  refine ⟨fun n ↦ G n∩F n,GenGammaFreePowerConfine.failure_inter hG hm,?_⟩
  intro n w hn hw
  have hf : fitEvent s m n w := hw.2
  exact signed_profile_is_supremum hn ha _ μ ε hε (hf hn).1
    (hb n w hn hw.1 _ (hf hn).1 (hf hn).2)

#print axioms signed_closed_fit_limit
end Asymptotics.LeftGammaJointFit
