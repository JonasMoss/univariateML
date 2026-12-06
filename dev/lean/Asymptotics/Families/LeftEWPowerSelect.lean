module

public import Asymptotics.Families.LeftEWPowerBulk
public import Asymptotics.Families.LeftGammaSelect

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWPowerSelect
open WeibullClan ExpWeibull LeftEWPowerTight
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def cap (a : ℝ) (n : ℕ) := max 1 (2*a*n)
noncomputable def lo (a : ℝ) (n : ℕ) := min 1 (a/(2*cap a n))
noncomputable def box (a : ℝ) (n : ℕ) : Set ExpWeibull.Param :=
  Icc 1 (cap a n) ×ˢ (Icc (-1) 1 ×ˢ Icc (lo a n) (max 1 (2*a)))

theorem lo_pos {a : ℝ} (ha : 0<a) (n : ℕ) : 0<lo a n :=
  lt_min one_pos (div_pos ha (by unfold cap; positivity))

theorem box_domain {a : ℝ} (ha : 0<a) (n : ℕ) : box a n⊆chartDomain := by
  intro q hq
  exact ⟨zero_lt_one.trans_le hq.1.1,(lo_pos ha n).trans_le hq.2.2.1⟩

noncomputable def clamp (a : ℝ) (n : ℕ) (q : ExpWeibull.Param) : ExpWeibull.Param :=
  (max 1 q.1,q.2.1,max (lo a n) q.2.2)

theorem clamp_eq {a : ℝ} {n : ℕ} {q : ExpWeibull.Param} (hq : q∈box a n) :
    clamp a n q=q := by
  unfold clamp
  rw [max_eq_right hq.1.1,max_eq_right hq.2.2.1]

theorem clamped_continuous {a : ℝ} (ha : 0<a) (n : ℕ) :
    Continuous (fun z : (Fin n→ℝ)×ExpWeibull.Param ↦ F z.1 (clamp a n z.2)) := by
  unfold F
  apply continuous_finsetSum
  intro i _
  unfold clamp logChartDensity residueZ logcdfZ
  have h (z : (Fin n→ℝ)×ExpWeibull.Param) :
      1-exp (-exp (max 1 z.2.1*(z.1 i-z.2.2.1)))≠0  := (sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (exp_pos _)))).ne'
  have h1 (z : (Fin n→ℝ)×ExpWeibull.Param) : max 1 z.2.1≠0 := (zero_lt_one.trans_le (le_max_left _ _)).ne'
  have h2 (z : (Fin n→ℝ)×ExpWeibull.Param) : max (lo a n) z.2.2.2≠0 := ((lo_pos ha n).trans_le (le_max_left _ _)).ne'
  dsimp only
  fun_prop (disch := first | exact h _ | exact h1 _ | exact h2 _)

theorem finite_selector {a : ℝ} (ha : 0<a) (n : ℕ) :
    ∃ f : (Fin n→ℝ)→ExpWeibull.Param,Measurable f ∧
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

noncomputable def sharpRate {n : ℕ} (y : Fin n→ℝ) :=
  ((∑ i,(contact y-y i))/(n:ℝ))⁻¹

theorem sharpRate_measurable (n : ℕ) : Measurable (sharpRate (n:=n)) := by
  unfold sharpRate contact
  exact ((Finset.measurable_fun_sum _ fun i _ ↦ (maxObs_measurable n).sub (measurable_pi_apply i)).div_const _).inv

theorem sharp_max {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (hB : 0<sharpRate y)
    {A M : ℝ} (hA : 0<A) (hM : contact y≤M) :
    sharp y A M≤sharp y (sharpRate y) (contact y) := by
  let B := sharpRate y
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hsum : ∑ i,(contact y-y i)=(n:ℝ)/B := by
    unfold B sharpRate
    rw [div_inv_eq_mul]
    field_simp
  have H := log_le_sub_one_of_pos (div_pos hA hB)
  rw [log_div hA.ne' hB.ne'] at H
  have H' := mul_le_mul_of_nonneg_left H hnR.le
  have hAB : B*((n:ℝ)/B)=n := by field_simp [show B≠0 from hB.ne']
  have hA' : sharp y A M≤sharp y A (contact y) := by
    unfold sharp
    apply Finset.sum_le_sum
    intro i _
    nlinarith only [mul_le_mul_of_nonneg_left hM hA.le]
  apply hA'.trans
  unfold sharp
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  simp_rw [show ∀ i : Fin n,y i-contact y=-(contact y-y i) from fun i ↦ by ring,Finset.sum_neg_distrib,hsum]
  change (n:ℝ)*log A+A*(-((n:ℝ)/B))≤(n:ℝ)*log B+B*(-((n:ℝ)/B))
  rw [mul_neg,mul_neg,hAB]
  linarith only [H',show (n:ℝ)*(A/B-1)=A*(n/B)-n by ring]

noncomputable def value {n : ℕ} (y : Fin n→ℝ) (q : ExpWeibull.Param) :=
  if q.1=0 then sharp y q.2.2 q.2.1 else F y q

def closedDomain {n : ℕ} (y : Fin n→ℝ) (q : ExpWeibull.Param) :=
  q∈chartDomain ∨ (q.1=0 ∧ q.2.1=contact y ∧ 0<q.2.2)

theorem select_data {a : ℝ} (ha : 0<a) (n : ℕ) :
    ∃ f : (Fin n→ℝ)→ExpWeibull.Param,Measurable f ∧
      ∀ y,0<sharpRate y → closedDomain y (f y) ∧
        sharp y (sharpRate y) (contact y)≤value y (f y) ∧
        ∀ p∈box a n,F y p≤value y (f y) := by
  obtain ⟨g,hg,hm⟩ := finite_selector ha n
  let B (y : Fin n→ℝ) : ExpWeibull.Param := (0,contact y,sharpRate y)
  have hB : Measurable B := measurable_const.prodMk ((maxObs_measurable n).prodMk (sharpRate_measurable n))
  have hS : Measurable (fun y : Fin n→ℝ ↦ sharp y (sharpRate y) (contact y)) := by
    unfold sharp
    exact Finset.measurable_fun_sum _ fun i _ ↦
      (sharpRate_measurable n).log.add ((sharpRate_measurable n).mul
        ((measurable_pi_apply i).sub (maxObs_measurable n)))
  have hF : Measurable (fun y ↦ F y (g y)) := by
    have H := (clamped_continuous ha n).measurable.comp (measurable_id.prodMk hg)
    have he : (fun y ↦ F y (clamp a n (g y)))=(fun y ↦ F y (g y)) := by funext y; rw [clamp_eq (hm y).1]
    exact he ▸ H
  let f (y : Fin n→ℝ) := if sharp y (sharpRate y) (contact y)<F y (g y) then g y else B y
  refine ⟨f,hg.ite (measurableSet_lt hS hF) hB,?_⟩
  intro y hy
  by_cases h : sharp y (sharpRate y) (contact y)<F y (g y)
  · have hgD := box_domain ha n (hm y).1
    simp only [f,if_pos h,value,if_neg hgD.1.ne']
    exact ⟨Or.inl hgD,h.le,(hm y).2⟩
  · simp only [f,if_neg h,B,value,if_pos rfl]
    exact ⟨Or.inr ⟨rfl,rfl,hy⟩,le_rfl,fun p hp ↦ ((hm y).2 hp).trans (le_of_not_gt h)⟩

theorem competitive_box {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → 0<sharpRate (fun i : Fin n ↦ -s.obs i ω) ∧
        ∀ q,competitive (fun i : Fin n ↦ -s.obs i ω) q → q∈box a n := by
  obtain ⟨G,hG,hb⟩ := LeftEWPowerRate.free_competitors_near ha s (min 1 (a/2)) 1
    (lt_min one_pos (half_pos ha)) one_pos
  obtain ⟨H,hH,ho⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let J (n : ℕ) := {ω | |Threshold.exponentialShape s n ω-a|<a/2}
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_dist.mp (LeftGammaRace.sharp_consistent ha s) (a/2) (half_pos ha)
    simpa only [J,Set.compl_setOf,not_lt,Real.dist_eq] using h
  refine ⟨fun n ↦ (G n∩H n)∩J n,GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter hG hH) hJ,?_⟩
  intro n ω hn hw
  let y : Fin n→ℝ := fun i ↦ -s.obs i ω
  have hS : sharpRate y=Threshold.exponentialShape s n ω := by
    unfold sharpRate Threshold.exponentialShape
    congr 1
    change (∑ i : Fin n,(contact y-(-s.obs i ω)))/(n:ℝ)=_
    simp only [sub_neg_eq_add]
    exact LeftEWPowerBulk.sample_gap ha s hn ω
  refine ⟨by rw [hS]; linarith [(abs_lt.mp (show |Threshold.exponentialShape s n ω-a|<a/2 from hw.2)).1],?_⟩
  intro q hq
  have hobs := (ho n ω hw.1.2).1
  have hf := hq.2 a ha 0 (fun i ↦ neg_nonpos.mpr (hobs i).le)
  have hn' := hb n ω hn hw.1.1 q hq.1
    (by simpa only [y,sharp,F,sub_zero,mul_neg,sub_eq_add_neg,neg_zero,add_zero] using hf)
  have hv := abs_lt.mp (hn'.2.1.trans_le (min_le_left _ _))
  have hA := abs_lt.mp (hn'.2.2.trans_le (min_le_right _ _))
  have hq1 : 0<q.1 := hq.1.1
  have hc : 0<q.2.2 := hq.1.2
  have ht := (contact_offset hn y hq).2.2
  have hAhi : q.1*q.2.2≤2*a := by linarith
  have hbn : q.1≤cap a n := by
    have h := mul_le_mul_of_nonneg_left ht.le hq1.le
    have h' := mul_le_mul_of_nonneg_right hAhi (Nat.cast_nonneg n)
    exact (by nlinarith only [h,h'] : q.1≤2*a*n).trans (le_max_right _ _)
  have hcl : lo a n≤q.2.2 := by
    apply (min_le_right _ _).trans
    apply (div_le_iff₀ (show 0<2*cap a n by unfold cap; positivity)).mpr
    nlinarith only [hA.1,mul_le_mul_of_nonneg_right hbn hc.le]
  have hcu : q.2.2≤max 1 (2*a) := by
    have H := mul_le_mul_of_nonneg_right hn'.1.le hc.le
    exact (by nlinarith only [H,hAhi] : q.2.2≤2*a).trans (le_max_right _ _)
  exact ⟨⟨hn'.1.le,hbn⟩,⟨hv.1.le,hv.2.le⟩,⟨hcl,hcu⟩⟩

theorem global_from_box {a : ℝ} {n : ℕ} (ha : 0<a) (hn : 0<n) (y : Fin n→ℝ)
    (hS : 0<sharpRate y) (hbox : ∀ q,competitive y q → q∈box a n)
    {q : ExpWeibull.Param} (hq : closedDomain y q)
    (hs : sharp y (sharpRate y) (contact y)≤value y q)
    (hf : ∀ p∈box a n,F y p≤value y q) :
    IsLUB (F y '' chartDomain) (value y q) := by
  have hcontact (M : ℝ) (hM : ∀ i,y i≤M) : contact y≤M := by
    obtain ⟨j,hj⟩ := maxObs_attained hn y
    change maxObs y≤M
    rw [← hj]
    exact hM j
  have hub : value y q∈upperBounds (F y '' chartDomain) := by
    rintro _ ⟨p,hp,rfl⟩
    by_contra! h
    have hc : competitive y p := ⟨hp,fun A hA M hM ↦
      ((sharp_max hn y hS hA (hcontact M hM)).trans hs).trans h.le⟩
    exact h.not_ge (hf p (hbox p hc))
  refine ⟨hub,?_⟩
  intro u hu
  rcases hq with hq|⟨h0,hv,hA⟩
  · rw [value,if_neg hq.1.ne']
    exact hu ⟨q,hq,rfl⟩
  · rw [value,if_pos h0,hv]
    exact sharp_dominated hn y hu hA (le_maxObs y)

def fitEvent {a : ℝ} (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω ExpWeibull.Param)
    (n : ℕ) (ω : Ω) : Prop :=
  let y : Fin n→ℝ := fun i ↦ -s.obs i ω
  closedDomain y (m.estimate n ω) ∧ IsLUB (F y '' chartDomain) (value y (m.estimate n ω))

theorem exists_closed_fit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω ExpWeibull.Param,
      Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0) := by
  classical
  let f (n : ℕ) := (select_data ha n).choose
  let Y (n : ℕ) (ω : Ω) : Fin n→ℝ := fun i ↦ -s.obs i ω
  have hY (n : ℕ) : AEMeasurable (Y n) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable.neg
  let m : EstimatorSequence Ω ExpWeibull.Param :=
    ⟨fun n ω ↦ f n ((hY n).mk (Y n) ω),fun n ↦
      (select_data ha n).choose_spec.1.comp (hY n).measurable_mk⟩
  refine ⟨m,?_⟩
  obtain ⟨G,hG,hb⟩ := competitive_box ha s
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnull : P {ω | Y n ω≠(hY n).mk (Y n) ω}=0 := by
    have H := (hY n).ae_eq_mk
    rwa [EventuallyEq,ae_iff] at H
  have hU := measure_union_le (μ:=P) (G n)ᶜ {ω | Y n ω≠(hY n).mk (Y n) ω}
  rw [hnull,add_zero] at hU
  apply le_trans _ hU
  apply measure_mono
  intro ω hw
  by_contra hh
  have hg : ω∈G n := not_not.mp (fun h ↦ hh (Or.inl h))
  have hy : Y n ω=(hY n).mk (Y n) ω := not_not.mp (fun h ↦ hh (Or.inr h))
  have he : m.estimate n ω=f n (Y n ω) := by simp only [m,← hy]
  obtain ⟨hS,hbox⟩ := hb n ω hn hg
  obtain ⟨hd,hs,hf⟩ := (select_data ha n).choose_spec.2 (Y n ω) hS
  apply hw
  change closedDomain (Y n ω) (m.estimate n ω) ∧ _
  rw [he]
  exact ⟨hd,global_from_box ha hn _ hS hbox hd hs hf⟩

#print axioms exists_closed_fit
end Asymptotics.LeftEWPowerSelect
