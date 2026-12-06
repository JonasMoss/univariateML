module

public import Asymptotics.Families.LeftEWPowerTight
public import Asymptotics.Families.LeftEWRetention

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWPowerBulk
open WeibullClan ExpWeibull LeftEWPowerTight
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exponent_score {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {q : ExpWeibull.Param} (hq : q∈chartDomain)
    (hf : IsMaxOn (F y) chartDomain q) :
    (q.1*q.2.2)⁻¹=(∑ i, (q.2.1-y i))/(n:ℝ)-
      (∑ i,ExpWeibullLayer.error (exp (q.1*(y i-q.2.1))))/((n:ℝ)*q.1) := by
  let b := q.1
  let v := q.2.1
  let c := q.2.2
  have hb : 0<b := hq.1
  have hc : 0<c := hq.2
  let f (r : ℝ) := F y (b,v,r)
  have hmax : IsMaxOn f (Ioi 0) c := by
    intro r hr
    exact hf (show (b,v,r)∈chartDomain from ⟨hb,hr⟩)
  have hd (i : Fin n) : HasDerivAt (fun r ↦ logChartDensity (y i) (b,v,r))
      (c⁻¹+logcdfZ (b*(y i-v))) c := by
    have h := ((hasDerivAt_log hc.ne').const_add (log b+residueZ (b*(y i-v)))).add
      ((hasDerivAt_id c).mul_const (logcdfZ (b*(y i-v))))
    apply (h.congr_of_eventuallyEq ?_).congr_deriv
    · simp
    · filter_upwards with r
      unfold logChartDensity
      simp
      ring
  have H := (hmax.isLocalMax (Ioi_mem_nhds hc)).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hd i))
  have he (i : Fin n) : logcdfZ (b*(y i-v))=
      b*(y i-v)+ExpWeibullLayer.error (exp (b*(y i-v))) := by
    unfold logcdfZ ExpWeibullLayer.error
    rw [log_exp]
    ring
  simp_rw [he] at H
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum,Finset.sum_sub_distrib] at H
  change (b*c)⁻¹=(∑ i,(v-y i))/(n:ℝ)-
    (∑ i,ExpWeibullLayer.error (exp (b*(y i-v))))/((n:ℝ)*b)
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  field_simp [hnR,hb.ne',hc.ne'] at H ⊢
  nlinarith only [H]

theorem correction_sum {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) {q : ExpWeibull.Param}
    (hq : competitive y q) :
    |∑ i,ExpWeibullLayer.error (exp (q.1*(y i-q.2.1)))|≤
      2*(n:ℝ)*q.2.2*(q.1*(contact y-q.2.1)) := by
  let z := q.1*(contact y-q.2.1)
  let loss (i : Fin n) := exp (q.1*(y i-q.2.1))-(q.2.2-1)*ExpWeibullLayer.error (exp (q.1*(y i-q.2.1)))
  have hs := hq.2 _ (mul_pos hq.1.1 hq.1.2) (contact y) (le_maxObs y)
  unfold F sharp at hs
  simp_rw [fun i : Fin n ↦ loss_identity (y i) hq.1] at hs
  change (∑ i,(log (q.1*q.2.2)+q.1*q.2.2*(y i-contact y)))≤
    ∑ i,(log (q.1*q.2.2)+q.1*q.2.2*(y i-q.2.1)-loss i) at hs
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum] at hs
  have hsum : ∑ i,loss i≤(n:ℝ)*q.2.2*z := by unfold z; nlinarith only [hs]
  have hpoint (i : Fin n) : |ExpWeibullLayer.error (exp (q.1*(y i-q.2.1)))|≤2*loss i := by
    have H := ExpWeibullLayer.error_bounds (exp_pos (q.1*(y i-q.2.1)))
    rw [abs_of_neg H.2]
    have H' := PowerLayerContactClearance.ew_loss_lower hq.1.2 (q.1*(y i-q.2.1))
    unfold loss
    linarith
  refine (Finset.abs_sum_le_sum_abs _ _).trans ?_
  have H := Finset.sum_le_sum (s:=(Finset.univ : Finset (Fin n))) fun i _ ↦ hpoint i
  rw [← Finset.mul_sum] at H
  nlinarith only [H,hsum]

theorem bulk_bound {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {q : ExpWeibull.Param} (hq : q∈chartDomain) (hf : IsMaxOn (F y) chartDomain q)
    {L Amax : ℝ} (hL : 0<L) (hAmax : 0<Amax)
    (hw : (n:ℝ)*q.1⁻¹≤L) (hA : q.1*q.2.2≤Amax) :
    |(n:ℝ)*((q.1*q.2.2)⁻¹-(∑ i,(contact y-y i))/(n:ℝ))|≤
      4*Amax*L^2+8*Amax^2*L^3 := by
  have hc := finite_competitive hn y hq hf
  obtain ⟨hC,hV⟩ := width_endpoint_bound hn y hc hL hAmax hw hA
  obtain ⟨hz,he,hthin⟩ := contact_offset hn y hc
  let z := q.1*(contact y-q.2.1)
  change 0<z at hz
  have hzB : z≤4*Amax*L := by
    have H := pow_div_factorial_le_exp z hz.le 2
    norm_num at H
    have H' : z/4≤(n:ℝ)*q.2.2 := by
      apply le_of_mul_le_mul_right (a:=z) _ hz
      nlinarith only [H,he]
    linarith
  have hC' := correction_sum hn y hc
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hwi : q.1⁻¹≤L := by
    have H := mul_le_mul_of_nonneg_right (show (1:ℝ)≤n by exact_mod_cast (show 1≤n by omega))
      (inv_nonneg.mpr hq.1.le)
    linarith
  have hE := exponent_score hn y hq hf
  rw [hE]
  have heq : (n:ℝ)*((∑ i,(q.2.1-y i))/(n:ℝ)-
      (∑ i,ExpWeibullLayer.error (exp (q.1*(y i-q.2.1))))/((n:ℝ)*q.1)-
      (∑ i,(contact y-y i))/(n:ℝ))=
      (n:ℝ)*(q.2.1-contact y)-
      q.1⁻¹*(∑ i,ExpWeibullLayer.error (exp (q.1*(y i-q.2.1)))) := by
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    field_simp [hnR.ne',hq.1.ne']
    ring
  rw [heq]
  apply (abs_sub _ _).trans
  rw [abs_mul,abs_of_pos hnR,abs_sub_comm q.2.1 (contact y),abs_mul,abs_of_pos (inv_pos.mpr hq.1)]
  have hs := mul_le_mul hC hzB hz.le (by positivity : 0≤Amax*L)
  have hE' : |∑ i,ExpWeibullLayer.error (exp (q.1*(y i-q.2.1)))|≤8*Amax^2*L^2 := by
    dsimp [z] at hs
    nlinarith only [hs,hC']
  have H := mul_le_mul hwi hE' (abs_nonneg _) hL.le
  nlinarith only [hV,H]

theorem sample_contact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) (ω : Ω) :
    contact (fun i : Fin n ↦ -s.obs i ω) = -Threshold.sampleMin s n ω := by
  let d : Fin n→ℝ := fun i ↦ s.obs i ω
  let M := LeftGammaRace.contact hn a d
  have hb (i : Fin n) : -d i≤M := LeftGammaRace.contact_upper hn ha d i
  have he : ∃ i : Fin n, -d i=M := by
    obtain ⟨j,hj⟩ := Twopiece4GedProfilePath.first_witness hn (LeftGammaRace.rawMarks a d)
    refine ⟨j,?_⟩
    unfold M LeftGammaRace.contact
    rw [hj]
    unfold LeftGammaRace.rawMarks
    have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    field_simp [hnR,ha.ne']
  obtain ⟨i,hi⟩ := he
  obtain ⟨j,hj⟩ := maxObs_attained hn (fun i : Fin n ↦ -d i)
  have h : contact (fun i : Fin n ↦ -d i)=M := by
    apply le_antisymm
    · change maxObs (fun i : Fin n ↦ -d i)≤M
      rw [← hj]
      exact hb j
    · rw [← hi]
      exact le_maxObs (fun i : Fin n ↦ -d i) i
  exact h.trans (LeftGammaRace.contact_sample hn ha s ω)

theorem sample_gap {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) (ω : Ω) :
    (∑ i : Fin n,(contact (fun i : Fin n ↦ -s.obs i ω)+s.obs i ω))/(n:ℝ)=
      Threshold.exponentialGapMean s n ω := by
  rw [sample_contact ha s hn]
  unfold Threshold.exponentialGapMean empiricalMean
  rw [← Fin.sum_univ_eq_sum_range]
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    smul_eq_mul,id_eq]
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  field_simp [hnR]
  ring

/-- Uniform rate control for every actual finite global maximizer, so
it remains meaningful on samples where no finite maximizer exists. -/
theorem uniform_rates {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ η:ℝ≥0∞,0<η → ∃ L>0,∃ C>0,∀ᶠ n in atTop,
      P {ω | ∃ q : ExpWeibull.Param,q∈chartDomain ∧ IsMaxOn (F (fun i : Fin n ↦ -s.obs i ω)) chartDomain q ∧
        (L<(n:ℝ)*q.1⁻¹ ∨ C<(n:ℝ)* |q.2.1+Threshold.sampleMin s n ω| ∨
          C < |(n:ℝ)*((q.1*q.2.2)⁻¹-Threshold.exponentialGapMean s n ω)|)}<η := by
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨L,hL,hW⟩ := uniform_width ha s (η/2) hη2
  obtain ⟨G,hG,hB⟩ := LeftEWPowerRate.free_competitors_near ha s a 1 ha one_pos
  obtain ⟨H,hH,hObs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let J (n : ℕ) := G n∩H n
  have hJ := GenGammaFreePowerConfine.failure_inter hG hH
  let C := 4*(2*a)*L^2+8*(2*a)^2*L^3
  have hC : 0<C := by unfold C; positivity
  refine ⟨L,hL,C,hC,?_⟩
  filter_upwards [hW,hJ.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ)] with n hWn hJn hn
  let Bad : Set Ω := {ω | ∃ q : ExpWeibull.Param,competitive (fun i : Fin n ↦ -s.obs i ω) q ∧ L<(n:ℝ)*q.1⁻¹}
  have hsub : {ω | ∃ q : ExpWeibull.Param,q∈chartDomain ∧ IsMaxOn (F (fun i : Fin n ↦ -s.obs i ω)) chartDomain q ∧
        (L<(n:ℝ)*q.1⁻¹ ∨ C<(n:ℝ)* |q.2.1+Threshold.sampleMin s n ω| ∨
          C < |(n:ℝ)*((q.1*q.2.2)⁻¹-Threshold.exponentialGapMean s n ω)|)}⊆(J n)ᶜ∪Bad := by
    intro ω hω
    by_contra h
    have hw : ω∈J n := not_not.mp (fun h' ↦ h (Or.inl h'))
    have hbad : ω∉Bad := fun h' ↦ h (Or.inr h')
    obtain ⟨q,hq,hf,hr⟩ := hω
    let y : Fin n→ℝ := fun i ↦ -s.obs i ω
    have hc := finite_competitive hn y hq hf
    have hW' : (n:ℝ)*q.1⁻¹≤L := by by_contra! h'; exact hbad ⟨q,hc,h'⟩
    have hobs := (hObs n ω hw.2).1
    have hfit := hc.2 a ha 0 (fun i ↦ neg_nonpos.mpr (hobs i).le)
    have hnear := hB n ω hn hw.1 q hq (by simpa only [sharp,F,y,sub_zero,mul_neg,sub_eq_add_neg,neg_zero,add_zero] using hfit)
    have hA : q.1*q.2.2≤2*a := by linarith [(abs_lt.mp hnear.2.2).2]
    obtain ⟨_,hV⟩ := width_endpoint_bound hn y hc hL (by positivity : 0<2*a) hW' hA
    have hB' := bulk_bound hn y hq hf hL (by positivity : 0<2*a) hW' hA
    have hM : contact y = -Threshold.sampleMin s n ω := sample_contact ha s hn ω
    rw [hM,abs_sub_comm,sub_neg_eq_add] at hV
    change |(n:ℝ)*((q.1*q.2.2)⁻¹-(∑ i : Fin n,(contact y-(-s.obs i ω)))/(n:ℝ))|≤C at hB'
    simp only [sub_neg_eq_add] at hB'
    rw [sample_gap ha s hn ω] at hB'
    have hV' : (n:ℝ)* |q.2.1+Threshold.sampleMin s n ω|≤C := by unfold C; nlinarith [show 0≤8*(2*a)^2*L^3 by positivity]
    exact hr.elim (fun h' ↦ h'.not_ge hW') (fun h' ↦ h'.elim (fun h'' ↦ h''.not_ge hV') (fun h'' ↦ h''.not_ge hB'))
  apply lt_of_le_of_lt ((measure_mono hsub).trans (measure_union_le _ _))
  change P (J n)ᶜ+P Bad<η
  by_cases ht : η=⊤
  · rw [ht] at hWn hJn ⊢
    exact ENNReal.add_lt_top.mpr ⟨by simpa using hJn,by simpa using hWn⟩
  · have H := ENNReal.add_lt_add hJn hWn
    rwa [ENNReal.add_halves] at H

noncomputable def bulkRate (q : ExpWeibull.Param) := q.1*q.2.2

theorem bulk_difference_rate {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : MaximizesInProbability s (fun d q ↦ logChartDensity (-d) q) chartDomain m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(bulkRate (m.estimate n ω)-Threshold.exponentialShape s n ω)) := by
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨L,hL,C,hC,hR⟩ := uniform_rates ha s (η/2) hη2
  obtain ⟨G,hG,hb⟩ := LeftEWPowerRate.free_competitors_near ha s (a/2) 1 (half_pos ha) one_pos
  obtain ⟨H,hH,hObs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let K (n : ℕ) := {ω | |Threshold.exponentialShape s n ω-a|<a/2}
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_dist.mp (LeftGammaRace.sharp_consistent ha s) (a/2) (half_pos ha)
    simpa only [K,Set.compl_setOf,not_lt,Real.dist_eq] using h
  let W (n : ℕ) : Set Ω := {ω | m.estimate n ω∈chartDomain ∧
      IsMaxOn (sampleLogLikelihood s (fun d q ↦ logChartDensity (-d) q) n ω) chartDomain (m.estimate n ω)}
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := hm
  let J (n : ℕ) := ((G n∩H n)∩K n)∩W n
  have hJ := GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter hG hH) hK) hW
  refine ⟨4*a^2*C,by positivity,?_⟩
  filter_upwards [hR,hJ.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ)] with n hRn hJn hn
  let Bad : Set Ω := {ω | ∃ q : ExpWeibull.Param,q∈chartDomain ∧ IsMaxOn (F (fun i : Fin n ↦ -s.obs i ω)) chartDomain q ∧
        (L<(n:ℝ)*q.1⁻¹ ∨ C<(n:ℝ)* |q.2.1+Threshold.sampleMin s n ω| ∨
          C < |(n:ℝ)*((q.1*q.2.2)⁻¹-Threshold.exponentialGapMean s n ω)|)}
  have hsub : {ω | 4*a^2*C<‖(n:ℝ)*(bulkRate (m.estimate n ω)-Threshold.exponentialShape s n ω)‖}⊆(J n)ᶜ∪Bad := by
    intro ω hω
    by_contra h
    have hw : ω∈J n := not_not.mp (fun h' ↦ h (Or.inl h'))
    have hbad : ω∉Bad := fun h' ↦ h (Or.inr h')
    let q := m.estimate n ω
    let y : Fin n→ℝ := fun i ↦ -s.obs i ω
    have hq : q∈chartDomain := hw.2.1
    have hf : IsMaxOn (F y) chartDomain q := by
      intro p hp
      have H := hw.2.2 hp
      change sampleLogLikelihood s (fun d q ↦ logChartDensity (-d) q) n ω p≤
        sampleLogLikelihood s (fun d q ↦ logChartDensity (-d) q) n ω q at H
      change F y p≤F y q
      simpa only [sampleLogLikelihood,F,y,← Fin.sum_univ_eq_sum_range] using H
    have hc := finite_competitive hn y hq hf
    have hobs := (hObs n ω hw.1.1.2).1
    have hfit := hc.2 a ha 0 (fun i ↦ neg_nonpos.mpr (hobs i).le)
    have hnear := hb n ω hn hw.1.1.1 q hq (by simpa only [sharp,F,y,sub_zero,mul_neg,sub_eq_add_neg,neg_zero,add_zero] using hfit)
    let A := bulkRate q
    let B := Threshold.exponentialShape s n ω
    have hA : 0<A := mul_pos hq.1 hq.2
    have hAhi : A≤2*a := by unfold A bulkRate; linarith [(abs_lt.mp hnear.2.2).2]
    have hBB := abs_lt.mp (show |B-a|<a/2 from hw.1.2)
    have hB : 0<B := by linarith [hBB.1]
    have hBhi : B≤2*a := by linarith [hBB.2]
    have hC' : |(n:ℝ)*(A⁻¹-B⁻¹)|≤C := by
      rw [show B⁻¹=Threshold.exponentialGapMean s n ω by unfold B Threshold.exponentialShape; rw [inv_inv]]
      by_contra! h'
      exact hbad ⟨q,hq,hf,Or.inr (Or.inr h')⟩
    have he : (n:ℝ)*(A-B)=-(A*B)*((n:ℝ)*(A⁻¹-B⁻¹)) := by field_simp [hA.ne',hB.ne']; ring
    change 4*a^2*C<‖(n:ℝ)*(A-B)‖ at hω
    rw [he,Real.norm_eq_abs,abs_mul,abs_neg,abs_of_pos (mul_pos hA hB)] at hω
    have H := mul_le_mul (mul_le_mul hAhi hBhi hB.le (by positivity : 0≤2*a)) hC'
      (abs_nonneg _) (by positivity : 0≤2*a*(2*a))
    nlinarith only [H,hω]
  apply lt_of_le_of_lt ((measure_mono hsub).trans (measure_union_le _ _))
  change P (J n)ᶜ+P Bad<η
  by_cases ht : η=⊤
  · rw [ht] at hRn hJn ⊢
    exact ENNReal.add_lt_top.mpr ⟨by simpa using hJn,by simpa using hRn⟩
  · have H := ENNReal.add_lt_add hJn hRn
    rwa [ENNReal.add_halves] at H

theorem bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : MaximizesInProbability s (fun d q ↦ logChartDensity (-d) q) chartDomain m) :
    TendstoInDistribution (rootNError (fun n ω ↦ bulkRate (m.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (Threshold.exponential_shape_limit ha s)
  · intro n
    have h : Measurable bulkRate := by unfold bulkRate; fun_prop
    exact (((h.comp (m.measurable_estimate n)).sub_const a).const_smul (sqrt (n:ℝ))).aemeasurable
  have hb := bulk_difference_rate ha s m hm
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hRt⟩ := hb η hη
  have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  filter_upwards [hRt,eventually_gt_atTop (0:ℕ),hsqrt.eventually (eventually_gt_atTop (R/ε))]
    with n hRn hn hlarge
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
  apply (measure_mono ?_).trans_lt hRn
  intro ω hw
  let A := bulkRate (m.estimate n ω)
  let B := Threshold.exponentialShape s n ω
  change ε≤‖sqrt (n:ℝ) • (A-a)-sqrt (n:ℝ) • (B-a)-0‖ at hw
  rw [smul_eq_mul,smul_eq_mul,sub_zero,show sqrt (n:ℝ)*(A-a)-sqrt (n:ℝ)*(B-a)=
    sqrt (n:ℝ)*(A-B) by ring,Real.norm_eq_abs,abs_mul,abs_of_pos hs] at hw
  change R<‖(n:ℝ)*(A-B)‖
  rw [Real.norm_eq_abs,abs_mul,abs_of_pos hnR]
  have hlarge' := (div_lt_iff₀ hε).mp (show R/ε<sqrt (n:ℝ) from hlarge)
  have H := mul_le_mul_of_nonneg_left hw hs.le
  rw [← mul_assoc,show sqrt (n:ℝ)*sqrt (n:ℝ)=(n:ℝ) by rw [← sq,sq_sqrt hnR.le]] at H
  linarith only [hlarge',H]

#print axioms bulk_limit
#print axioms uniform_rates
#print axioms bulk_bound
end Asymptotics.LeftEWPowerBulk
