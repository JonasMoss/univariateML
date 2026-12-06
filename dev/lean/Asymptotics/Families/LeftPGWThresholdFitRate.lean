module
public import Asymptotics.Families.LeftPGWThresholdBulk

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPGWThresholdFitRate
open LeftPGWThresholdBulk LeftPGWThresholdLocal LeftPGWThresholdSelect LeftPGWThresholdScore
open LeftPGWThresholdSeparation LeftPGWThresholdTruth LeftPGWThresholdHazard
open PowerLayerExperiment WeibullClan Twopiece4GedProfilePath
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem positive_ae (a : ℝ) : ∀ᵐ d ∂conditionalLaw a,0<d := by
  have hzero : conditionalLaw a {0}=0 := withDensity_absolutelyContinuous volume _ (measure_singleton _)
  have hn : ∀ᵐ d ∂conditionalLaw a,d≠0 := by
    rw [ae_iff]
    simpa using hzero
  filter_upwards [support_ae a,hn] with d hd hne
  exact lt_of_le_of_ne hd hne.symm

theorem truth_lt_sharp {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (ha : 0<a) (hy : ∀ i,0<y i) :
    (∑ i,truthLog a (y i))<sharp y a (first hn y) := by
  obtain ⟨j,hj⟩ := first_witness hn y
  have hm : 0<first hn y := hj ▸ hy j
  unfold sharp UnivariateML.PGWEnvelope.thresholdProduct
  apply Finset.sum_lt_sum
  · intro i _
    have H := PowerLayerContactClearance.hazardLoss_decreasing
      (mul_nonneg ha.le (sub_nonneg.mpr (first_le hn y i)))
      (mul_le_mul_of_nonneg_left (show y i-first hn y≤y i by linarith) ha.le)
    unfold truthLog UnivariateML.PGWEnvelope.loss PowerLayerContactClearance.hazardLoss at *
    linarith
  · refine ⟨j,Finset.mem_univ _,?_⟩
    rw [hj]
    unfold truthLog UnivariateML.PGWEnvelope.loss
    simp only [sub_self,mul_zero,zero_add,exp_zero]
    linarith [add_one_lt_exp (mul_pos ha (hy j)).ne']

theorem sharp_rate_near {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (ha : 0<a) (hy : ∀ i,0<y i)
    {e A : ℝ} (hA : 0<A)
    (hcol : ∀ q∈chartDomain,(∑ i,truthLog a (y i))≤F y q → |q.1*q.2.2-a|<e)
    (hwin : sharp y a (first hn y)≤sharp y A (first hn y)) : |A-a|≤e := by
  obtain ⟨i,hi⟩ := first_witness hn y
  obtain ⟨b,c,v,hb,hc,_,_,hK,hL⟩ :=
    UnivariateML.PGWEnvelope.threshold_contact_reachable (i:=i) (fun j ↦ hi ▸ first_le hn y j)
      hA (ρ:=1) ⟨one_pos,le_rfl⟩
  have H : Tendsto (fun t ↦ F y (b t,v t,c t)) atTop (𝓝 (sharp y A (first hn y))) := by
    apply (show Tendsto _ _ (𝓝 (sharp y A (first hn y))) from by simpa [sharp,hi] using hL).congr'
    filter_upwards [hb,hc] with t hb' hc'
    exact (pgw_log_sum (p:=(b t,v t,c t)) ⟨hb',hc'⟩ y).symm
  have hP : ∀ᶠ t in atTop, |b t*c t-a|≤e := by
    filter_upwards [hb,hc,H.eventually (Ioi_mem_nhds ((truth_lt_sharp hn y ha hy).trans_le hwin))] with t ht hct hw
    exact (hcol _ ⟨ht,hct⟩ hw.le).le
  exact le_of_tendsto (hK.sub_const a).abs hP

theorem fit_rate_near (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (e : ℝ) (he : 0<e) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w (hn : 0<n),w∈G n → ∀ q,closedDomain hn (fun i : Fin n ↦ s.obs i w) q →
        IsLUB (F (fun i : Fin n ↦ s.obs i w) '' chartDomain) (value (fun i : Fin n ↦ s.obs i w) q) →
        (∀ i : Fin n,0<s.obs i w) ∧ |rate q-a|≤e := by
  obtain ⟨G,hG,hcol⟩ := free_competitors_near ha s 1 e one_pos he
  let S : Set Ω := {w | ∀ i : ℕ,0<s.obs i w}
  have hS : P Sᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0<d)) |>.mpr (positive_ae a)
  refine ⟨fun n ↦ G n∩S,GenGammaFreePowerConfine.failure_inter hG (by simp [hS]),?_⟩
  intro n w hn hw q hq hf
  let y : Fin n→ℝ := fun i ↦ s.obs i w
  have hy (i : Fin n) : 0<y i := hw.2 i
  refine ⟨hy,?_⟩
  have hwin := sharp_dominated hn y hf.1 ha
  rcases hq with hq|hq
  · have hcomp : competitive hn y q := ⟨hq,fun A hA ↦ by
      have H := sharp_dominated hn y hf.1 hA
      simpa [value,hq.1.ne'] using H⟩
    have H := hcol n w hn hw.1 q hq (competitive_truth hn y ha (fun i ↦ (hy i).le) hcomp)
    simpa [rate,hq.1.ne'] using H.2.2.le
  · have hC : sharp y a (first hn y)≤sharp y q.2.2 (first hn y) := by
      simpa [value,hq.1,hq.2.1] using hwin
    have H := sharp_rate_near hn y ha hy hq.2.2 (fun p hp h ↦ (hcol n w hn hw.1 p hp h).2.2) hC
    simpa [rate,hq.1] using H

theorem fit_rate_consistent (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ rate (m.estimate n w)) atTop (fun _ ↦ a) := by
  rw [tendstoInMeasure_iff_norm]
  intro e he
  obtain ⟨G,hG,hc⟩ := fit_rate_near ha s (e/2) (half_pos he)
  have hF := GenGammaFreePowerConfine.failure_inter hG (show Tendsto (fun n ↦ P ({w | fitEvent s m n w}:Set Ω)ᶜ) atTop (𝓝 0) from hm)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hF (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hw hgood
  have hg : w∈G n∩{w | fitEvent s m n w} := hgood
  obtain ⟨hn',hq,hf⟩ := hg.2
  have H := (hc n w hn hg.1 _ hq hf).2
  change e≤‖rate (m.estimate n w)-a‖ at hw
  rw [Real.norm_eq_abs] at hw
  linarith

theorem first_hazard_le (ha : 0<a) {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (hy : ∀ i,0≤y i) :
    first hn y≤first hn (fun i ↦ hazard a (y i)) := by
  obtain ⟨j,hj⟩ := first_witness hn (fun i ↦ hazard a (y i))
  rw [hj]
  have H := hazard_ge_dist ha (x:=0) (y:=y j) le_rfl (hy j)
  have h0 : hazard a 0=0 := by simp [hazard]
  rw [h0,sub_zero,sub_zero] at H
  exact (first_le hn y j).trans H

theorem min_eq {ν : Measure ℝ} (s : IIDSample P ν) {n : ℕ} (hn : 0<n) (w : Ω) :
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

#print axioms fit_rate_consistent


theorem fit_bounds_event (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ η : ℝ≥0∞,0<η → ∃ C>0,∀ᶠ n in atTop,
      P {w | ¬(fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
       (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤C)}<η := by
  intro η hη
  let _ := isProbabilityMeasure_expMeasure ha
  let t := hazardSample ha s
  have hη3 : 0<η/3 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨L,hL,B,hB,hW⟩ := LeftPGWThresholdOffset.uniform_coords ha s (η/3) hη3
  obtain ⟨M,hM,hMt⟩ := boundedInProbability_of_limit (Threshold.exponential_min_limit ha t) (η/3) hη3
  obtain ⟨G,hG,hc⟩ := fit_rate_near ha s a ha
  let J (n : ℕ) := G n∩{w | fitEvent s m n w}
  have hJ := GenGammaFreePowerConfine.failure_inter hG (show Tendsto (fun n ↦ P ({w | fitEvent s m n w}:Set Ω)ᶜ) atTop (𝓝 0) from hm)
  refine ⟨M+L*B+L,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hW,hMt,hJ.eventually (Iio_mem_nhds hη3)] with n hn hwidth hmin hJ'
  let Bad := {w | ∃ q : PGW.Param,∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q ∧
    ((n:ℝ)*q.1⁻¹>L ∨ q.1*(q.2.1-first hn (fun i : Fin n ↦ s.obs i w))>B)}
  let A := {w | M<‖(n:ℝ)*Threshold.sampleMin t n w‖}
  have hsub : {w | ¬(fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
       (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤M+L*B+L)}⊆(J n)ᶜ∪Bad∪A := by
    intro w hw
    by_contra! H
    have hJw : w∈J n := by by_contra h; exact H (Or.inl (Or.inl h))
    have hfit := hJw.2
    obtain ⟨hn',hq,hmax⟩ := hfit
    let q := m.estimate n w
    let y : Fin n→ℝ := fun i ↦ s.obs i w
    obtain ⟨hy,hK⟩ := hc n w hn hJw.1 q hq hmax
    have hy0 (i : Fin n) : 0≤y i := (hy i).le
    have hmr : (n:ℝ)*first hn y≤M := by
      have h : ‖(n:ℝ)*Threshold.sampleMin t n w‖≤M := le_of_not_gt (fun h ↦ H (Or.inr h))
      change ‖(n:ℝ)*Threshold.sampleMin t n w‖≤M at h
      rw [← min_eq t hn w] at h
      change ‖(n:ℝ)*first hn (fun i : Fin n ↦ hazard a (y i))‖≤M at h
      have HH := first_hazard_le ha hn y hy0
      have H' := mul_le_mul_of_nonneg_left HH (Nat.cast_nonneg (α:=ℝ) n)
      exact H'.trans ((le_abs_self _).trans (by simpa only [Real.norm_eq_abs] using h))
    have hm0 : 0≤first hn y := by obtain ⟨i,hi⟩ := first_witness hn y; rw [hi]; exact hy0 i
    have hK' : rate q≤2*a := by linarith [(abs_le.mp hK).2]
    apply hw
    refine ⟨hJw.2,hy0,hK',?_⟩
    rcases hq with hq|hq
    · have hcomp : competitive hn y q := ⟨hq,fun A hA ↦ by
        have H := sharp_dominated hn y hmax.1 hA
        simpa [value,hq.1.ne'] using H⟩
      have hL' : (n:ℝ)*q.1⁻¹≤L := le_of_not_gt fun h ↦ H (Or.inl (Or.inr ⟨q,hn,hcomp,Or.inl h⟩))
      have hB' : q.1*(q.2.1-first hn y)≤B := le_of_not_gt fun h ↦ H (Or.inl (Or.inr ⟨q,hn,hcomp,Or.inr h⟩))
      have hv := (contact_gain hn y hcomp).1
      have hv0 : 0<q.2.1 := by linarith
      have hh := mul_le_mul hL' hB' (mul_nonneg hq.1.le hv.le) hL.le
      have he : (n:ℝ)*q.1⁻¹*(q.1*(q.2.1-first hn y))=(n:ℝ)*(q.2.1-first hn y) := by field_simp [hq.1.ne'] <;> exact div_self (show q.1≠0 from hq.1.ne')
      rw [he] at hh
      change (n:ℝ)*(|q.2.1|+q.1⁻¹)≤_
      rw [abs_of_pos hv0]
      linarith
    · change (n:ℝ)*(|q.2.1|+q.1⁻¹)≤_
      rw [show q.1=0 from hq.1,show q.2.1=first hn y from hq.2.1,inv_zero,add_zero,abs_of_nonneg hm0]
      linarith [mul_pos hL hB]
  have hA : P A<η/3 := by
    have H : ∀ w,rootNError (Threshold.sampleMin t) 0 n w= sqrt (n:ℝ)*Threshold.sampleMin t n w := by intro w; simp [rootNError,smul_eq_mul]
    exact hmin
  calc
    _ ≤ P ((J n)ᶜ∪Bad∪A) := measure_mono hsub
    _ ≤ P (J n)ᶜ+P Bad+P A := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hJ' hwidth) hA
    _ = η := by
      rw [← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]

#print axioms fit_bounds_event


theorem rootN_tight (ha : 0<a) (s : IIDSample P (conditionalLaw a)) (m : EstimatorSequence Ω PGW.Param)
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    BoundedInProbability P (rootNError (fun n w ↦ rate (m.estimate n w)) a) := by
  intro η hη
  have hη3 : 0<η/3 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨C,hC,hCt⟩ := fit_bounds_event ha s m hm (η/3) hη3
  obtain ⟨B,hB,hBt⟩ := boundedInProbability_of_limit (sample_score_limit ha s) (η/3) hη3
  let U := |∫ d,scoreEnvelope a d ∂conditionalLaw a|+1
  have hU : 0<U := by unfold U; positivity
  let J (n : ℕ) : Set Ω := {w | empiricalMean s (scoreEnvelope a) n w≤U}
  have hmeas : Measurable (scoreEnvelope a) := by unfold scoreEnvelope; fun_prop
  have hJ : Tendsto (fun n ↦ P (J n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      exact nullMeasurableSet_le ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hmeas.comp_aemeasurable (s.law i).aemeasurable).const_smul ((n:ℝ)⁻¹)) aemeasurable_const
    · filter_upwards [s.empiricalMean_tendsto_ae hmeas (envelope_integrable ha)] with w hw
      exact (hw.eventually (Iio_mem_nhds (by unfold U; linarith [le_abs_self (∫ d,scoreEnvelope a d ∂conditionalLaw a)]))).mono fun n h ↦ h.le
  refine ⟨2*a^2*(B+C*U),by positivity,?_⟩
  filter_upwards [hCt,hBt,hJ.eventually (Iio_mem_nhds hη3),eventually_ge_atTop (max 1 (Nat.ceil C))] with n hnC hnB hnJ hn
  have hn0 : 0<n := by omega
  have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  have hCn : C≤(n:ℝ) := (Nat.le_ceil _).trans (Nat.cast_le.mpr ((le_max_right _ _).trans hn))
  let A := {w | ¬(fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
       (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤C)}
  let T := {w | B<‖(sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,score a (s.obs i w)‖}
  have hsub : {w | 2*a^2*(B+C*U)<‖rootNError (fun n w ↦ rate (m.estimate n w)) a n w‖}⊆A∪T∪(J n)ᶜ := by
    intro w hw
    by_contra! H
    have hgood : fitEvent s m n w ∧ (∀ i : Fin n,0≤s.obs i w) ∧ rate (m.estimate n w)≤2*a ∧
       (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)≤C :=
      not_not.mp (fun h ↦ H (Or.inl (Or.inl h)))
    have hJw : w∈J n := by by_contra h; exact H (Or.inr h)
    have hB' : ‖(sqrt (n:ℝ))⁻¹*∑ i∈Finset.range n,score a (s.obs i w)‖≤B :=
      le_of_not_gt (fun h ↦ H (Or.inl (Or.inr h)))
    let y : Fin n→ℝ := fun i ↦ s.obs i w
    let q := m.estimate n w
    obtain ⟨hn',hq,hmax⟩ := hgood.1
    have h := rootN_bound hn0 ha y hgood.2.1 hq hmax hgood.2.2.1 hC.le hCn hgood.2.2.2
    have hS : |(∑ i,score a (y i))|≤sqrt (n:ℝ)*B := by
      rw [← Fin.sum_univ_eq_sum_range,Real.norm_eq_abs,abs_mul,abs_of_nonneg (inv_nonneg.mpr (sqrt_nonneg _))] at hB'
      change (sqrt (n:ℝ))⁻¹*|(∑ i,score a (y i))|≤B at hB'
      exact (by rw [← div_eq_inv_mul] at hB'; simpa [mul_comm] using (div_le_iff₀ (sqrt_pos.mpr hnR)).mp hB')
    have hU' : (∑ i,scoreEnvelope a (y i))≤(n:ℝ)*U := by
      have H : empiricalMean s (scoreEnvelope a) n w≤U := hJw
      unfold empiricalMean at H
      rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul,← div_eq_inv_mul] at H
      exact (by simpa [y,mul_comm] using (div_le_iff₀ hnR).mp H)
    have hE : (C/n)*∑ i,scoreEnvelope a (y i)≤C*U := by
      have H := mul_le_mul_of_nonneg_left hU' (div_nonneg hC.le hnR.le)
      rwa [show C/(n:ℝ)*((n:ℝ)*U)=C*U by field_simp [hnR.ne']] at H
    have hs : 1≤sqrt (n:ℝ) := (le_sqrt (by norm_num) hnR.le).2 (by norm_num; exact_mod_cast ((le_max_left _ _).trans hn))
    have hZ := mul_le_mul_of_nonneg_left hs (show 0≤C*U by positivity)
    have hQ : (n:ℝ)*|rate q-a|≤sqrt (n:ℝ)*(2*a^2*(B+C*U)) := by
      have H := mul_le_mul_of_nonneg_left (add_le_add hS hE) (show 0≤2*a^2 by positivity)
      have H' := mul_le_mul_of_nonneg_left hZ (show 0≤2*a^2 by positivity)
      nlinarith only [h,H,H']
    change 2*a^2*(B+C*U)<‖sqrt (n:ℝ) • (rate q-a)‖ at hw
    rw [norm_smul,Real.norm_of_nonneg (sqrt_nonneg _),Real.norm_eq_abs] at hw
    have H := mul_lt_mul_of_pos_left hw (sqrt_pos.mpr hnR)
    rw [show sqrt (n:ℝ)*(sqrt (n:ℝ)*|rate q-a|)=(n:ℝ)*|rate q-a| by rw [← mul_assoc,← pow_two,sq_sqrt hnR.le]] at H
    nlinarith only [H,hQ]
  calc
    _ ≤ P (A∪T∪(J n)ᶜ) := measure_mono hsub
    _ ≤ P A+P T+P (J n)ᶜ := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hnC hnB) hnJ
    _ = η := by
      rw [← ENNReal.add_div,← ENNReal.add_div,← two_mul,← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]

theorem exists_closed_rates (ha : 0<a) (s : IIDSample P (conditionalLaw a)) :
    ∃ m : EstimatorSequence Ω PGW.Param,Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0) ∧
      BoundedInProbability P (rootNError (fun n w ↦ rate (m.estimate n w)) a) ∧
      BoundedInProbability P (fun n w ↦ (n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)) := by
  obtain ⟨m,hm⟩ := exists_closed_fit ha s
  refine ⟨m,hm,rootN_tight ha s m hm,?_⟩
  intro η hη
  obtain ⟨C,hC,hB⟩ := fit_bounds_event ha s m hm η hη
  refine ⟨C,hC.le,?_⟩
  filter_upwards [hB] with n hn
  apply (measure_mono ?_).trans_lt hn
  intro w hw hgood
  have hq := hgood.2.2.2
  obtain ⟨hn',hdom,_⟩ := hgood.1
  have hb : 0≤(m.estimate n w).1 := hdom.elim (fun h ↦ h.1.le) (fun h ↦ h.1.symm.le)
  change C<‖(n:ℝ)*(|(m.estimate n w).2.1|+(m.estimate n w).1⁻¹)‖ at hw
  rw [Real.norm_of_nonneg (mul_nonneg (Nat.cast_nonneg n) (add_nonneg (abs_nonneg _) (inv_nonneg.mpr hb)))] at hw
  exact hw.not_ge hq

#print axioms exists_closed_rates
end Asymptotics.LeftPGWThresholdFitRate
