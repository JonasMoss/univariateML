module

public import Asymptotics.Families.LeftEWPowerSelect

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWPowerClosedRate
open WeibullClan ExpWeibull LeftEWPowerSelect LeftEWPowerTight LeftEWPowerBulk
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def rate (q : ExpWeibull.Param) := if q.1=0 then q.2.2 else q.1*q.2.2
theorem rate_measurable : Measurable rate := by
  unfold rate
  exact measurable_snd.snd.ite (measurableSet_eq_fun measurable_fst measurable_const)
    (measurable_fst.mul measurable_snd.snd)

theorem finite_global {n : ℕ} {y : Fin n→ℝ} {q : ExpWeibull.Param}
    (hq : q∈chartDomain) (hf : IsLUB (F y '' chartDomain) (value y q)) :
    IsMaxOn (F y) chartDomain q := by
  intro p hp
  have H := hf.1 ⟨p,hp,rfl⟩
  change F y p≤F y q
  simpa only [value,if_neg hq.1.ne'] using H

theorem sharp_gap_eq {n : ℕ} (hn : 0<n) {y : Fin n→ℝ} {q : ExpWeibull.Param}
    (hq : q.1=0 ∧ q.2.1=contact y ∧ 0<q.2.2)
    (hf : IsLUB (F y '' chartDomain) (value y q)) :
    q.2.2⁻¹=(∑ i,(contact y-y i))/(n:ℝ) := by
  let f (r : ℝ) := sharp y r (contact y)
  have hm : IsMaxOn f (Ioi 0) q.2.2 := by
    intro r hr
    have H := sharp_dominated hn y hf.1 hr (le_maxObs y)
    change sharp y r (contact y)≤sharp y q.2.2 (contact y)
    simpa only [value,if_pos hq.1,hq.2.1,contact] using H
  have hd (i : Fin n) : HasDerivAt (fun r ↦ log r+r*(y i-contact y))
      (q.2.2⁻¹+(y i-contact y)) q.2.2 := by
    convert (hasDerivAt_log hq.2.2.ne').add ((hasDerivAt_id q.2.2).mul_const (y i-contact y)) using 1 <;> first | rfl | simp
  have H := (hm.isLocalMax (Ioi_mem_nhds hq.2.2)).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hd i))
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at H ⊢
  apply (eq_div_iff (show (n:ℝ)≠0 from Nat.cast_ne_zero.mpr hn.ne')).mpr
  linarith

theorem closed_difference_rate {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(rate (m.estimate n ω)-Threshold.exponentialShape s n ω)) := by
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨L,hL,C,hC,hR⟩ := uniform_rates ha s (η/2) hη2
  obtain ⟨G,hG,hb⟩ := LeftEWPowerRate.free_competitors_near ha s (a/2) 1 (half_pos ha) one_pos
  obtain ⟨H,hH,hObs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let K (n : ℕ) := {ω | |Threshold.exponentialShape s n ω-a|<a/2}
  have hK : Tendsto (fun n ↦ P (K n)ᶜ) atTop (𝓝 0) := by
    have h := tendstoInMeasure_iff_dist.mp (LeftGammaRace.sharp_consistent ha s) (a/2) (half_pos ha)
    simpa only [K,Set.compl_setOf,not_lt,Real.dist_eq] using h
  let W (n : ℕ) : Set Ω := {ω | fitEvent s m n ω}
  have hW : Tendsto (fun n ↦ P (W n)ᶜ) atTop (𝓝 0) := hm
  let J (n : ℕ) := ((G n∩H n)∩K n)∩W n
  have hJ := GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter hG hH) hK) hW
  refine ⟨4*a^2*C,by positivity,?_⟩
  filter_upwards [hR,hJ.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ)] with n hRn hJn hn
  let Bad : Set Ω := {ω | ∃ q : ExpWeibull.Param,q∈chartDomain ∧ IsMaxOn (F (fun i : Fin n ↦ -s.obs i ω)) chartDomain q ∧
        (L<(n:ℝ)*q.1⁻¹ ∨ C<(n:ℝ)* |q.2.1+Threshold.sampleMin s n ω| ∨
          C < |(n:ℝ)*((q.1*q.2.2)⁻¹-Threshold.exponentialGapMean s n ω)|)}
  have hsub : {ω | 4*a^2*C<‖(n:ℝ)*(rate (m.estimate n ω)-Threshold.exponentialShape s n ω)‖}⊆(J n)ᶜ∪Bad := by
    intro ω hω
    by_contra h
    have hw : ω∈J n := not_not.mp (fun h' ↦ h (Or.inl h'))
    have hbad : ω∉Bad := fun h' ↦ h (Or.inr h')
    let q := m.estimate n ω
    let y : Fin n→ℝ := fun i ↦ -s.obs i ω
    have hfit : fitEvent s m n ω := hw.2
    have hq : closedDomain y q := hfit.1
    have hf : IsLUB (F y '' chartDomain) (value y q) := hfit.2
    let B := Threshold.exponentialShape s n ω
    have hBB := abs_lt.mp (show |B-a|<a/2 from hw.1.2)
    have hB : 0<B := by linarith [hBB.1]
    have hBhi : B≤2*a := by linarith [hBB.2]
    rcases hq with hq|hq
    · have hf := finite_global hq hf
      have hc := finite_competitive hn y hq hf
      have hobs := (hObs n ω hw.1.1.2).1
      have hfit := hc.2 a ha 0 (fun i ↦ neg_nonpos.mpr (hobs i).le)
      have hnear := hb n ω hn hw.1.1.1 q hq (by simpa only [sharp,F,y,sub_zero,mul_neg,sub_eq_add_neg,neg_zero,add_zero] using hfit)
      let A := q.1*q.2.2
      have hA : 0<A := mul_pos hq.1 hq.2
      have hAhi : A≤2*a := by unfold A; linarith [(abs_lt.mp hnear.2.2).2]
      have hC' : |(n:ℝ)*(A⁻¹-B⁻¹)|≤C := by
        rw [show B⁻¹=Threshold.exponentialGapMean s n ω by unfold B Threshold.exponentialShape; rw [inv_inv]]
        by_contra! h'
        exact hbad ⟨q,hq,hf,Or.inr (Or.inr h')⟩
      have he : (n:ℝ)*(A-B)=-(A*B)*((n:ℝ)*(A⁻¹-B⁻¹)) := by field_simp [hA.ne',hB.ne']; ring
      change 4*a^2*C<‖(n:ℝ)*(rate q-B)‖ at hω
      rw [show rate q=A by simp [rate,A,hq.1.ne'],he,Real.norm_eq_abs,abs_mul,abs_neg,abs_of_pos (mul_pos hA hB)] at hω
      have H := mul_le_mul (mul_le_mul hAhi hBhi hB.le (by positivity : 0≤2*a)) hC'
        (abs_nonneg _) (by positivity : 0≤2*a*(2*a))
      nlinarith only [H,hω]
    · have he := sharp_gap_eq hn hq hf
      change q.2.2⁻¹=(∑ i : Fin n,(contact y-(-s.obs i ω)))/(n:ℝ) at he
      simp only [sub_neg_eq_add] at he
      rw [sample_gap ha s hn ω] at he
      have hB' : q.2.2=B := by unfold B Threshold.exponentialShape; rw [← he,inv_inv]
      change 4*a^2*C<‖(n:ℝ)*(rate q-B)‖ at hω
      simp [rate,hq.1,hB'] at hω
      linarith [show 0≤4*a^2*C by positivity]
  apply lt_of_le_of_lt ((measure_mono hsub).trans (measure_union_le _ _))
  change P (J n)ᶜ+P Bad<η
  by_cases ht : η=⊤
  · rw [ht] at hRn hJn ⊢
    exact ENNReal.add_lt_top.mpr ⟨by simpa using hJn,by simpa using hRn⟩
  · have H := ENNReal.add_lt_add hJn hRn
    rwa [ENNReal.add_halves] at H

theorem closed_bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω ExpWeibull.Param)
    (hm : Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n ω ↦ rate (m.estimate n ω)) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  apply limit_of_sub_tendstoInMeasure (Threshold.exponential_shape_limit ha s)
  · intro n
    exact (((rate_measurable.comp (m.measurable_estimate n)).sub_const a).const_smul (sqrt (n:ℝ))).aemeasurable
  have hb := closed_difference_rate ha s m hm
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
  let A := rate (m.estimate n ω)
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

theorem exists_closed_bulk_limit {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∃ m : EstimatorSequence Ω ExpWeibull.Param,
      Tendsto (fun n ↦ P {ω | ¬fitEvent s m n ω}) atTop (𝓝 0) ∧
      TendstoInDistribution (rootNError (fun n ω ↦ rate (m.estimate n ω)) a)
        atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  obtain ⟨m,hm⟩ := exists_closed_fit ha s
  exact ⟨m,hm,closed_bulk_limit ha s m hm⟩

#print axioms exists_closed_bulk_limit
end Asymptotics.LeftEWPowerClosedRate
