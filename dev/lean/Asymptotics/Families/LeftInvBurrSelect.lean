module
public import Asymptotics.Families.LeftInvBurrOffset

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrSelect
open LeftInvBurrLocal LeftInvBurrWidth LeftInvBurrRate Twopiece4GedProfilePath
open Burr (Chart domain logDensity z)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def cap (a : ℝ) (n : ℕ) := LeftEWPowerSelect.cap a n
noncomputable def lo (a : ℝ) (n : ℕ) := LeftEWPowerSelect.lo a n
noncomputable def box (a : ℝ) (n : ℕ) : Set Chart :=
  Icc (lo a n) (max 1 (2*a)) ×ˢ (Icc 1 (cap a n) ×ˢ Icc (-1) 1)

theorem box_domain {a : ℝ} (ha : 0<a) (n : ℕ) : box a n⊆domain := by
  intro q hq
  exact ⟨(LeftEWPowerSelect.lo_pos ha n).trans_le hq.1.1,one_pos.trans_le hq.2.1.1,mem_univ _⟩

noncomputable def clamp (a : ℝ) (n : ℕ) (q : Chart) : Chart :=
  (max (lo a n) q.1,max 1 q.2.1,q.2.2)

theorem clamp_eq {a : ℝ} {n : ℕ} {q : Chart} (hq : q∈box a n) :
    clamp a n q=q := by unfold clamp; rw [max_eq_right hq.1.1,max_eq_right hq.2.1.1]

theorem clamped_continuous {a : ℝ} (ha : 0<a) (n : ℕ) :
    Continuous (fun z : (Fin n→ℝ)×Chart ↦ F z.1 (clamp a n z.2)) := by
  unfold F
  apply continuous_finsetSum
  intro i _
  unfold clamp logDensity z UnivariateML.BurrHeld.softplus
  have h1 (z : (Fin n→ℝ)×Chart) : max (lo a n) z.2.1≠0 :=
    ((LeftEWPowerSelect.lo_pos ha n).trans_le (le_max_left _ _)).ne'
  have h2 (z : (Fin n→ℝ)×Chart) : max 1 z.2.2.1≠0 := (one_pos.trans_le (le_max_left _ _)).ne'
  let u (z : (Fin n→ℝ)×Chart) := max (lo a n) z.2.1
  let v (z : (Fin n→ℝ)×Chart) := max 1 z.2.2.1
  let t (z : (Fin n→ℝ)×Chart) := v z*(z.1 i-z.2.2.2)
  have hu : Continuous u := continuous_const.max continuous_snd.fst
  have hv : Continuous v := continuous_const.max continuous_snd.snd.fst
  have ht : Continuous t := hv.mul (((continuous_apply i).comp continuous_fst).sub continuous_snd.snd.snd)
  exact (((hu.log h1).add (hv.log h2)).add ht).sub
    ((hu.add continuous_const).mul ((continuous_const.add (continuous_exp.comp ht)).log
      (fun q ↦ (add_pos zero_lt_one (exp_pos (t q))).ne')))

theorem finite_selector {a : ℝ} (ha : 0<a) (n : ℕ) :
    ∃ f : (Fin n→ℝ)→Chart,Measurable f ∧
      ∀ y,f y∈box a n ∧ IsMaxOn (F y) (box a n) (f y) := by
  have hne : (1,1,0)∈box a n := ⟨⟨min_le_left _ _,le_max_left _ _⟩,
    ⟨le_rfl,le_max_left _ _⟩,⟨by norm_num,by norm_num⟩⟩
  obtain ⟨f,hf,hm⟩ := SupportCompactSelector.exists_measurable_argmax
    (L:=fun y q ↦ F y (clamp a n q))
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)) ⟨_,hne⟩ (clamped_continuous ha n)
  refine ⟨f,hf,fun y ↦ ⟨(hm y).1,?_⟩⟩
  intro q hq
  have H := (hm y).2 hq
  change F y (clamp a n q)≤F y (clamp a n (f y)) at H
  change F y q≤F y (f y)
  simpa only [clamp_eq hq,clamp_eq (hm y).1] using H

noncomputable def sharpRate {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) :=
  ((∑ i,(y i-first hn y))/(n:ℝ))⁻¹

theorem sharpRate_meas (n : ℕ) (hn : 0<n) : Measurable (sharpRate hn) := by
  unfold sharpRate
  exact ((Finset.measurable_fun_sum _ fun i _ ↦ (measurable_pi_apply i).sub (first_continuous hn).measurable).div_const _).inv

theorem sharp_max {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (hB : 0<sharpRate hn y)
    {A : ℝ} (hA : 0<A) : sharp y A (first hn y)≤sharp y (sharpRate hn y) (first hn y) := by
  let B := sharpRate hn y
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hsum : ∑ i,(y i-first hn y)=(n:ℝ)/B := by unfold B sharpRate; rw [div_inv_eq_mul]; field_simp
  have H := log_le_sub_one_of_pos (div_pos hA hB)
  rw [log_div hA.ne' hB.ne'] at H
  have H' := mul_le_mul_of_nonneg_left H hnR.le
  have hAB : B*((n:ℝ)/B)=n := by field_simp [show B≠0 from hB.ne']
  unfold sharp
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,hsum]
  change (n:ℝ)*log A-A*((n:ℝ)/B)≤(n:ℝ)*log B-B*((n:ℝ)/B)
  rw [hAB]
  linarith only [H',show (n:ℝ)*(A/B-1)=A*(n/B)-n by ring]

noncomputable def value {n : ℕ} (y : Fin n→ℝ) (q : Chart) :=
  if q.2.1=0 then sharp y q.1 q.2.2 else F y q

def closedDomain {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (q : Chart) :=
  q∈domain ∨ (q.2.1=0 ∧ q.2.2=first hn y ∧ 0<q.1)

theorem select_data {a : ℝ} (ha : 0<a) (n : ℕ) (hn : 0<n) :
    ∃ f : (Fin n→ℝ)→Chart,Measurable f ∧
      ∀ y,0<sharpRate hn y → closedDomain hn y (f y) ∧
        sharp y (sharpRate hn y) (first hn y)≤value y (f y) ∧
        ∀ p∈box a n,F y p≤value y (f y) := by
  obtain ⟨g,hg,hm⟩ := finite_selector ha n
  let B (y : Fin n→ℝ) : Chart := (sharpRate hn y,0,first hn y)
  have hB : Measurable B := (sharpRate_meas n hn).prodMk (measurable_const.prodMk (first_continuous hn).measurable)
  have hS : Measurable (fun y : Fin n→ℝ ↦ sharp y (sharpRate hn y) (first hn y)) := by
    unfold sharp
    exact Finset.measurable_fun_sum _ fun i _ ↦ (sharpRate_meas n hn).log.sub
      ((sharpRate_meas n hn).mul ((measurable_pi_apply i).sub (first_continuous hn).measurable))
  have hF : Measurable (fun y ↦ F y (g y)) := by
    have H := (clamped_continuous ha n).measurable.comp (measurable_id.prodMk hg)
    have he : (fun y ↦ F y (clamp a n (g y)))=(fun y ↦ F y (g y)) := by funext y; rw [clamp_eq (hm y).1]
    exact he ▸ H
  let f (y : Fin n→ℝ) := if sharp y (sharpRate hn y) (first hn y)<F y (g y) then g y else B y
  refine ⟨f,hg.ite (measurableSet_lt hS hF) hB,?_⟩
  intro y hy
  by_cases h : sharp y (sharpRate hn y) (first hn y)<F y (g y)
  · have hgD := box_domain ha n (hm y).1
    simp only [f,ite_eq_left h,value,ite_eq_right hgD.2.1.ne']
    exact ⟨Or.inl hgD,h.le,(hm y).2⟩
  · simp only [f,ite_eq_right h,B,value,ite_eq_left rfl]
    exact ⟨Or.inr ⟨rfl,rfl,hy⟩,le_rfl,fun p hp ↦ ((hm y).2 hp).trans (le_of_not_gt h)⟩

theorem first_sample {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) (w : Ω) :
    first hn (fun i : Fin n ↦ s.obs i w)=Threshold.sampleMin s n w := by
  rw [Threshold.sampleMin_eq_fin s hn]
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  letI : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  unfold UnivariateML.Endpoint.sampleMin
  obtain ⟨i,hi,he⟩ := Finset.mem_image.mp (Finset.min'_mem (Finset.univ.image d) (Finset.univ_nonempty.image d))
  change first hn d=_
  rw [← he]
  apply first_eq
  intro j
  rw [he]
  exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨j,Finset.mem_univ _,rfl⟩)

theorem sharpRate_sample {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) (w : Ω) :
    sharpRate hn (fun i : Fin n ↦ s.obs i w)=Threshold.exponentialShape s n w := by
  unfold sharpRate Threshold.exponentialShape
  congr 1
  rw [first_sample ha s hn w]
  unfold Threshold.exponentialGapMean empiricalMean
  simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Fin.sum_univ_eq_sum_range,smul_eq_mul,id_eq]
  field_simp [Nat.cast_ne_zero.mpr hn.ne']

theorem competitive_box {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w (hn : 0<n),w∈G n → 0<sharpRate hn (fun i : Fin n ↦ s.obs i w) ∧
        ∀ q,competitive hn (fun i : Fin n ↦ s.obs i w) q → q∈box a n := by
  obtain ⟨G,hG,hb⟩ := free_competitors_near ha s (min 1 (a/2)) 1 (lt_min one_pos (half_pos ha)) one_pos
  obtain ⟨H,hH,ho⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let J (n : ℕ) := {w | |Threshold.exponentialShape s n w-a|<a/2}
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_dist.mp (LeftGammaRace.sharp_consistent ha s) (a/2) (half_pos ha)
    simpa only [J,Set.compl_setOf,not_lt,Real.dist_eq] using h
  refine ⟨fun n ↦ (G n∩H n)∩J n,GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter hG hH) hJ,?_⟩
  intro n w hn hw
  refine ⟨by rw [sharpRate_sample ha s hn w]; linarith [(abs_lt.mp (show |Threshold.exponentialShape s n w-a|<a/2 from hw.2)).1],?_⟩
  intro q hq
  have hobs (i : Fin n) : 0≤s.obs i w := ((ho n w hw.1.2).1 i).le
  have hn' := hb n w hn hw.1.1 q hq.1 (competitive_truth hn ha _ hobs hq)
  have hv := abs_lt.mp (hn'.2.1.trans_le (min_le_left _ _))
  have hA := abs_lt.mp (hn'.2.2.trans_le (min_le_right _ _))
  have hk : 0<q.1 := hq.1.1
  have hbp : 0<q.2.1 := hq.1.2.1
  have ht := (contact_offset hn _ hq).2
  have hAhi : q.1*q.2.1≤2*a := by linarith
  have hbn : q.2.1≤cap a n := by
    have h := mul_le_mul_of_nonneg_left ht.le hbp.le
    have h' := mul_le_mul_of_nonneg_right hAhi (Nat.cast_nonneg n)
    exact (by nlinarith only [h,h'] : q.2.1≤2*a*n).trans (le_max_right _ _)
  have hcl : lo a n≤q.1 := by
    apply (min_le_right _ _).trans
    apply (div_le_iff₀ (show 0<2*cap a n by unfold cap LeftEWPowerSelect.cap; positivity)).mpr
    nlinarith only [hA.1,mul_le_mul_of_nonneg_right hbn hk.le]
  have hcu : q.1≤max 1 (2*a) := by
    have H := mul_le_mul_of_nonneg_right hn'.1.le hk.le
    exact (by nlinarith only [H,hAhi] : q.1≤2*a).trans (le_max_right _ _)
  exact ⟨⟨hcl,hcu⟩,⟨hn'.1.le,hbn⟩,⟨hv.1.le,hv.2.le⟩⟩

theorem global_from_box {a : ℝ} {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    (hS : 0<sharpRate hn y) (hbox : ∀ q,competitive hn y q → q∈box a n)
    {q : Chart} (hq : closedDomain hn y q)
    (hs : sharp y (sharpRate hn y) (first hn y)≤value y q)
    (hf : ∀ p∈box a n,F y p≤value y q) : IsLUB (F y '' domain) (value y q) := by
  have hub : value y q∈upperBounds (F y '' domain) := by
    rintro _ ⟨p,hp,rfl⟩
    by_contra! h
    have hc : competitive hn y p := ⟨hp,fun A hA ↦ ((sharp_max hn y hS hA).trans hs).trans h.le⟩
    exact h.not_ge (hf p (hbox p hc))
  refine ⟨hub,?_⟩
  intro u hu
  rcases hq with hq|⟨h0,hv,hA⟩
  · rw [value,ite_eq_right hq.2.1.ne']; exact hu ⟨q,hq,rfl⟩
  · rw [value,ite_eq_left h0,hv]; exact sharp_dominated hn y hu hA (first_le hn y)

def fitEvent {a : ℝ} (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Chart)
    (n : ℕ) (w : Ω) : Prop :=
  ∃ hn : 0<n,let y : Fin n→ℝ := fun i ↦ s.obs i w
  closedDomain hn y (m.estimate n w) ∧ IsLUB (F y '' domain) (value y (m.estimate n w))

theorem exists_closed_fit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω Chart,Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) := by
  classical
  let f (n : ℕ) := if hn : 0<n then (select_data ha n hn).choose else fun _ ↦ (0,0,0)
  have hf (n : ℕ) : Measurable (f n) := by
    by_cases hn : 0<n
    · simp only [f,dite_eq_left hn]; exact (select_data ha n hn).choose_spec.1
    · simp [f,hn]
  let Y (n : ℕ) (w : Ω) : Fin n→ℝ := fun i ↦ s.obs i w
  have hY (n : ℕ) : AEMeasurable (Y n) P := AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  let m : EstimatorSequence Ω Chart :=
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
  have hsel := (select_data ha n hn).choose_spec.2 (Y n w) (hb n w hn hg).1
  apply hw
  refine ⟨hn,?_⟩
  have hm : m.estimate n w=(select_data ha n hn).choose (Y n w) := by
    change f n ((hY n).mk (Y n) w)=_
    rw [← he]
    simp only [f,dite_eq_left hn]
  rw [hm]
  exact ⟨hsel.1,global_from_box hn _ (hb n w hn hg).1 (hb n w hn hg).2 hsel.1 hsel.2.1 hsel.2.2⟩

#print axioms exists_closed_fit
end Asymptotics.LeftInvBurrSelect
