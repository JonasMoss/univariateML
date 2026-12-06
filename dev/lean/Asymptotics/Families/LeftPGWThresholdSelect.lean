module
public import Asymptotics.Families.LeftPGWThresholdOffset
public import Asymptotics.Families.LeftEWLayerReported

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdSelect
open LeftPGWThresholdLocal LeftPGWThresholdSeparation LeftPGWThresholdDrift LeftPGWThresholdTruth
open PowerLayerExperiment WeibullClan Twopiece4GedProfilePath
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def cap (a : ℝ) (n : ℕ) := max 1 (2*a*n)
noncomputable def lo (a : ℝ) (n : ℕ) := min 1 (a/(2*cap a n))
noncomputable def box (a : ℝ) (n : ℕ) : Set PGW.Param :=
  Icc 1 (cap a n) ×ˢ (Icc (-1) 1 ×ˢ Icc (lo a n) (max 1 (2*a)))

theorem lo_pos {a : ℝ} (ha : 0<a) (n : ℕ) : 0<lo a n :=
  lt_min one_pos (div_pos ha (by unfold cap; positivity))

theorem box_domain {a : ℝ} (ha : 0<a) (n : ℕ) : box a n⊆chartDomain := by
  intro q hq
  exact ⟨zero_lt_one.trans_le hq.1.1,(lo_pos ha n).trans_le hq.2.2.1⟩

noncomputable def clamp (a : ℝ) (n : ℕ) (q : PGW.Param) : PGW.Param :=
  (max 1 q.1,q.2.1,max (lo a n) q.2.2)

theorem clamp_eq {a : ℝ} {n : ℕ} {q : PGW.Param} (hq : q∈box a n) :
    clamp a n q=q := by
  unfold clamp
  rw [max_eq_right hq.1.1,max_eq_right hq.2.2.1]

theorem clamped_continuous {a : ℝ} (ha : 0<a) (n : ℕ) :
    Continuous (fun z : (Fin n→ℝ)×PGW.Param ↦ F z.1 (clamp a n z.2)) := by
  unfold F
  apply continuous_finsetSum
  intro i _
  have h (z : (Fin n→ℝ)×PGW.Param) : clamp a n z.2∈chartDomain :=
    ⟨one_pos.trans_le (le_max_left _ _),(lo_pos ha n).trans_le (le_max_left _ _)⟩
  simp_rw [point_split _ (h _)]
  unfold clamp GB2LayerCommon.softplus PowerLayerContactClearance.hazardLoss
  have h1 (z : (Fin n→ℝ)×PGW.Param) : max 1 z.2.1 * max (lo a n) z.2.2.2≠0 :=
    (mul_pos (one_pos.trans_le (le_max_left _ _)) ((lo_pos ha n).trans_le (le_max_left _ _))).ne'
  have h2 (z : (Fin n→ℝ)×PGW.Param) : 1+exp (max 1 z.2.1*(z.2.2.1-z.1 i))≠0 := by positivity
  have h3 (z : (Fin n→ℝ)×PGW.Param) : 1+exp (max 1 z.2.1*(z.1 i-z.2.2.1))≠0 := by positivity
  dsimp only
  fun_prop (disch := first | exact h1 _ | exact h2 _ | exact h3 _)

theorem finite_selector {a : ℝ} (ha : 0<a) (n : ℕ) :
    ∃ f : (Fin n→ℝ)→PGW.Param,Measurable f ∧
      ∀ y,f y∈box a n ∧ IsMaxOn (F y) (box a n) (f y) := by
  have hne : (1,0,1)∈box a n := ⟨⟨le_rfl,le_max_left _ _⟩,
    ⟨by norm_num,by norm_num⟩,⟨min_le_left _ _,le_max_left _ _⟩⟩
  obtain ⟨f,hf,hm⟩ := SupportCompactSelector.exists_measurable_argmax
    (L:=fun y q ↦ F y (clamp a n q))
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)) ⟨_,hne⟩ (clamped_continuous ha n)
  refine ⟨f,hf,fun y ↦ ⟨(hm y).1,?_⟩⟩
  intro q hq
  have H := (hm y).2 hq
  change F y (clamp a n q)≤F y (clamp a n (f y)) at H
  change F y q≤F y (f y)
  simpa only [clamp_eq hq,clamp_eq (hm y).1] using H


theorem sharp_continuous {a : ℝ} (ha : 0<a) {n : ℕ} (hn : 0<n) :
    Continuous (fun z : (Fin n→ℝ)×ℝ ↦ sharp z.1 (max (a/2) z.2) (first hn z.1)) := by
  unfold sharp UnivariateML.PGWEnvelope.thresholdProduct UnivariateML.PGWEnvelope.loss
  apply continuous_finsetSum
  intro i _
  have hk (z : (Fin n→ℝ)×ℝ) : max (a/2) z.2≠0 := ((half_pos ha).trans_le (le_max_left _ _)).ne'
  have hc : Continuous (fun z : (Fin n→ℝ)×ℝ ↦ first hn z.1) := (first_continuous hn).comp continuous_fst
  fun_prop (disch := exact hk _)

theorem sharp_selector {a : ℝ} (ha : 0<a) {n : ℕ} (hn : 0<n) :
    ∃ f : (Fin n→ℝ)→ℝ,Measurable f ∧
      ∀ y,f y∈Icc (a/2) (2*a) ∧ IsMaxOn (fun k ↦ sharp y k (first hn y)) (Icc (a/2) (2*a)) (f y) := by
  obtain ⟨f,hf,hm⟩ := SupportCompactSelector.exists_measurable_argmax
    (L:=fun y k ↦ sharp y (max (a/2) k) (first hn y)) (isCompact_Icc : IsCompact (Icc (a/2) (2*a)))
    ⟨a,by constructor <;> linarith⟩ (sharp_continuous ha hn)
  refine ⟨f,hf,fun y ↦ ⟨(hm y).1,?_⟩⟩
  intro k hk
  have H := (hm y).2 hk
  change sharp y (max (a/2) k) (first hn y)≤sharp y (max (a/2) (f y)) (first hn y) at H
  change sharp y k (first hn y)≤sharp y (f y) (first hn y)
  simpa only [max_eq_right hk.1,max_eq_right (hm y).1.1] using H

noncomputable def value {n : ℕ} (y : Fin n→ℝ) (q : PGW.Param) :=
  if q.1=0 then sharp y q.2.2 q.2.1 else F y q

def closedDomain {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (q : PGW.Param) :=
  q∈chartDomain ∨ (q.1=0 ∧ q.2.1=first hn y ∧ 0<q.2.2)

theorem select_data {a : ℝ} (ha : 0<a) (n : ℕ) (hn : 0<n) :
    ∃ f : (Fin n→ℝ)→PGW.Param,Measurable f ∧
      ∀ y,closedDomain hn y (f y) ∧
        (∀ A∈Icc (a/2) (2*a),sharp y A (first hn y)≤value y (f y)) ∧
        ∀ p∈box a n,F y p≤value y (f y) := by
  obtain ⟨g,hg,hm⟩ := finite_selector ha n
  obtain ⟨k,hk,hK⟩ := sharp_selector ha hn
  let B (y : Fin n→ℝ) : PGW.Param := (0,first hn y,k y)
  have hB : Measurable B := measurable_const.prodMk ((first_continuous hn).measurable.prodMk hk)
  have hS : Measurable (fun y : Fin n→ℝ ↦ sharp y (k y) (first hn y)) := by
    have H := (sharp_continuous ha hn).measurable.comp (measurable_id.prodMk hk)
    simpa only [Function.comp_def,id_eq,max_eq_right (hK _).1.1] using H
  have hF : Measurable (fun y ↦ F y (g y)) := by
    have H := (clamped_continuous ha n).measurable.comp (measurable_id.prodMk hg)
    have he : (fun y ↦ F y (clamp a n (g y)))=(fun y ↦ F y (g y)) := by funext y; rw [clamp_eq (hm y).1]
    exact he ▸ H
  let f (y : Fin n→ℝ) := if sharp y (k y) (first hn y)<F y (g y) then g y else B y
  refine ⟨f,hg.ite (measurableSet_lt hS hF) hB,?_⟩
  intro y
  by_cases h : sharp y (k y) (first hn y)<F y (g y)
  · have hgD := box_domain ha n (hm y).1
    simp only [f,ite_eq_left h,value,ite_eq_right hgD.1.ne']
    exact ⟨Or.inl hgD,fun A hA ↦ ((hK y).2 hA).trans h.le,(hm y).2⟩
  · simp only [f,ite_eq_right h,B,value,ite_eq_left rfl]
    exact ⟨Or.inr ⟨rfl,rfl,(half_pos ha).trans_le (hK y).1.1⟩,(hK y).2,
      fun p hp ↦ ((hm y).2 hp).trans (le_of_not_gt h)⟩

#print axioms select_data


theorem truth_le_sharp {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {a : ℝ}
    (ha : 0<a) (hy : ∀ i,0≤y i) : (∑ i,truthLog a (y i))≤sharp y a (first hn y) := by
  have hm : 0≤first hn y := by obtain ⟨j,hj⟩ := first_witness hn y; rw [hj]; exact hy j
  unfold sharp UnivariateML.PGWEnvelope.thresholdProduct
  apply Finset.sum_le_sum
  intro i _
  have H := PowerLayerContactClearance.hazardLoss_decreasing
    (mul_nonneg ha.le (sub_nonneg.mpr (first_le hn y i)))
    (mul_le_mul_of_nonneg_left (show y i-first hn y≤y i by linarith) ha.le)
  unfold truthLog UnivariateML.PGWEnvelope.loss PowerLayerContactClearance.hazardLoss at *
  linarith

theorem sharp_large_loses {a : ℝ} (ha : 0<a) {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    (hcol : ∀ q∈chartDomain,(∑ i,truthLog a (y i))≤F y q → |q.1*q.2.2-a|<a/4)
    {A : ℝ} (hA : 0<A) (hout : A∉Icc (a/2) (2*a)) :
    sharp y A (first hn y)≤∑ i,truthLog a (y i) := by
  by_contra! h
  obtain ⟨i,hi⟩ := first_witness hn y
  obtain ⟨b,c,v,hb,hc,_,_,hK,hL⟩ :=
    UnivariateML.PGWEnvelope.threshold_contact_reachable (i:=i) (fun j ↦ hi ▸ first_le hn y j)
      hA (ρ:=1) ⟨one_pos,le_rfl⟩
  have H : Tendsto (fun t ↦ F y (b t,v t,c t)) atTop (𝓝 (sharp y A (first hn y))) := by
    apply (show Tendsto _ _ (𝓝 (sharp y A (first hn y))) from by simpa [sharp,hi] using hL).congr'
    filter_upwards [hb,hc] with t hb' hc'
    exact (pgw_log_sum (p:=(b t,v t,c t)) ⟨hb',hc'⟩ y).symm
  have hP : ∀ᶠ t in atTop, |b t*c t-a|≤a/4 := by
    filter_upwards [hb,hc,H.eventually (Ioi_mem_nhds h)] with t ht hct hwin
    exact (hcol _ ⟨ht,hct⟩ hwin.le).le
  have hC : |A-a|≤a/4 := le_of_tendsto (hK.sub_const a).abs hP
  exact hout ⟨by linarith [(abs_le.mp hC).1],by linarith [(abs_le.mp hC).2]⟩

theorem competitive_box {a : ℝ} (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w (hn : 0<n),w∈G n →
        (∀ A>0,A∉Icc (a/2) (2*a) → sharp (fun i : Fin n ↦ s.obs i w) A (first hn (fun i : Fin n ↦ s.obs i w))≤
          sharp (fun i : Fin n ↦ s.obs i w) a (first hn (fun i : Fin n ↦ s.obs i w))) ∧
        ∀ q,competitive hn (fun i : Fin n ↦ s.obs i w) q → q∈box a n := by
  obtain ⟨δ,hδ,J,hJ,hdrift⟩ := drift_event ha s (e:=1) one_pos
  let e := min (min 1 (a/4)) δ
  have he : 0<e := lt_min (lt_min one_pos (by positivity)) hδ
  obtain ⟨G,hG,hcol⟩ := free_competitors_near ha s 1 e one_pos he
  refine ⟨fun n ↦ G n∩J n,GenGammaFreePowerConfine.failure_inter hG hJ,?_⟩
  intro n w hn hw
  have hy := (hdrift n w hn hw.2).1
  let y : Fin n→ℝ := fun i ↦ s.obs i w
  have hc (q : PGW.Param) (hq : q∈chartDomain) (h : (∑ i,truthLog a (y i))≤F y q) :=
    hcol n w hn hw.1 q hq h
  refine ⟨fun A hA hout ↦ (sharp_large_loses ha hn y (fun q hq hw ↦ (hc q hq hw).2.2.trans_le
      ((min_le_left _ _).trans (min_le_right _ _))) hA hout).trans (truth_le_sharp hn y ha hy),?_⟩
  intro q hq
  obtain ⟨hb,hv,hA⟩ := hc q hq.1 (competitive_truth hn y ha hy hq)
  have hV := abs_lt.mp (hv.trans_le ((min_le_left _ _).trans (min_le_left _ _)))
  have hA' := abs_lt.mp (hA.trans_le ((min_le_left _ _).trans (min_le_right _ _)))
  have hAk : q.1*q.2.2≤a+δ := by linarith [(abs_lt.mp (hA.trans_le (min_le_right _ _))).2]
  have hD := (hdrift n w hn hw.2).2 _ (mul_pos hq.1.1 hq.1.2) hAk
  have hD' : drift hn y (q.1*q.2.2)≤(n:ℝ)*(2*a) := by unfold drift y; nlinarith only [hD]
  have hbn : q.1≤cap a n := by
    have H := (contact_width_lower hn y hq).le.trans hD'
    exact (show q.1≤2*a*n by linarith).trans (le_max_right _ _)
  have hcl : lo a n≤q.2.2 := by
    apply (min_le_right _ _).trans
    apply (div_le_iff₀ (show 0<2*cap a n by unfold cap; positivity)).mpr
    nlinarith only [ha,hA'.1,mul_le_mul_of_nonneg_right hbn hq.1.2.le]
  have hcu : q.2.2≤max 1 (2*a) := by
    have H := mul_le_mul_of_nonneg_right hb.le hq.1.2.le
    exact (show q.2.2≤2*a by linarith).trans (le_max_right _ _)
  exact ⟨⟨hb.le,hbn⟩,⟨hV.1.le,hV.2.le⟩,⟨hcl,hcu⟩⟩

theorem global_from_box {a : ℝ} (ha : 0<a) {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    (hS : ∀ A>0,A∉Icc (a/2) (2*a) → sharp y A (first hn y)≤sharp y a (first hn y))
    (hbox : ∀ q,competitive hn y q → q∈box a n)
    {q : PGW.Param} (hq : closedDomain hn y q)
    (hs : ∀ A∈Icc (a/2) (2*a),sharp y A (first hn y)≤value y q)
    (hf : ∀ p∈box a n,F y p≤value y q) : IsLUB (F y '' chartDomain) (value y q) := by
  have hS' (A : ℝ) (hA : 0<A) : sharp y A (first hn y)≤value y q := by
    by_cases h : A∈Icc (a/2) (2*a)
    · exact hs A h
    · exact (hS A hA h).trans (hs a (by constructor <;> linarith))
  have hub : value y q∈upperBounds (F y '' chartDomain) := by
    rintro _ ⟨p,hp,rfl⟩
    by_contra! h
    have hc : competitive hn y p := ⟨hp,fun A hA ↦ (hS' A hA).trans h.le⟩
    exact h.not_ge (hf p (hbox p hc))
  refine ⟨hub,?_⟩
  intro u hu
  rcases hq with hq|⟨h0,hv,hA⟩
  · rw [value,ite_eq_right hq.1.ne']; exact hu ⟨q,hq,rfl⟩
  · rw [value,ite_eq_left h0,hv]; exact sharp_dominated hn y hu hA

def fitEvent {a : ℝ} (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (n : ℕ) (w : Ω) : Prop :=
  ∃ hn : 0<n,let y : Fin n→ℝ := fun i ↦ s.obs i w
  closedDomain hn y (m.estimate n w) ∧ IsLUB (F y '' chartDomain) (value y (m.estimate n w))

theorem exists_closed_fit {a : ℝ} (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ m : EstimatorSequence Ω PGW.Param,Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) := by
  classical
  let f (n : ℕ) := if hn : 0<n then (select_data ha n hn).choose else fun _ ↦ (0,0,0)
  have hf (n : ℕ) : Measurable (f n) := by
    by_cases hn : 0<n
    · simp only [f,dite_eq_left hn]; exact (select_data ha n hn).choose_spec.1
    · simp [f,hn]
  let Y (n : ℕ) (w : Ω) : Fin n→ℝ := fun i ↦ s.obs i w
  have hY (n : ℕ) : AEMeasurable (Y n) P := AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  let m : EstimatorSequence Ω PGW.Param :=
    ⟨fun n w ↦ f n ((hY n).mk (Y n) w),fun n ↦ (hf n).comp (hY n).measurable_mk⟩
  refine ⟨m,?_⟩
  obtain ⟨G,hG,hb⟩ := competitive_box ha s
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnull : P {w | Y n w≠(hY n).mk (Y n) w}=0 := by
    have H := (hY n).ae_eq_mk
    rwa [EventuallyEq,ae_iff] at H
  have hU := measure_union_le (μ:=P) (G n)ᶜ {w | Y n w≠(hY n).mk (Y n) w}
  rw [hnull,add_zero] at hU
  apply le_trans _ hU
  apply measure_mono
  intro w hw
  by_contra! h
  have hg : w∈G n := by by_contra H; exact h (Or.inl H)
  have he : Y n w=(hY n).mk (Y n) w := not_not.mp (fun H ↦ h (Or.inr H))
  have hsel := (select_data ha n hn).choose_spec.2 (Y n w)
  apply hw
  refine ⟨hn,?_⟩
  have hm : m.estimate n w=(select_data ha n hn).choose (Y n w) := by
    change f n ((hY n).mk (Y n) w)=_
    rw [← he]
    simp only [f,dite_eq_left hn]
  rw [hm]
  exact ⟨hsel.1,global_from_box ha hn _ (hb n w hn hg).1 (hb n w hn hg).2 hsel.1 hsel.2.1 hsel.2.2⟩


#print axioms exists_closed_fit
end Asymptotics.LeftPGWThresholdSelect
