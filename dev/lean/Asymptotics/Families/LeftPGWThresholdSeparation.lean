module
public import Asymptotics.Families.LeftPGWThresholdConsistent
import all UnivariateML.Family.PGWEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftPGWThresholdSeparation
open PowerLayerExperiment LeftPGWThresholdTruth LeftPGWThresholdConsistent LeftPGWThresholdCollar
open UnivariateML.PGWEnvelope (loss)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem bulk_cont (q : ℝ×ℝ) : Continuous (fun y ↦ bulkUpper y q) := by unfold bulkUpper loss; fun_prop

theorem bulk_param_cont {q : ℝ×ℝ} (hq : 0<q.1) (y : ℝ) : ContinuousAt (bulkUpper y) q := by
  unfold bulkUpper loss
  have h := continuous_fst.continuousAt.log hq.ne'
  have h' : Continuous (fun z : ℝ×ℝ ↦ z.1*max (y-z.2) 0) := by fun_prop
  exact h.add ((h'.continuousAt.add_const 1).sub (continuous_exp.continuousAt.comp h'.continuousAt))

theorem bulk_log_upper {q : ℝ×ℝ} (y : ℝ) : bulkUpper y q≤log q.1 := by
  unfold bulkUpper loss
  linarith [add_one_le_exp (q.1*max (y-q.2) 0)]

theorem density_tail {k : ℝ} (hk : 0<k) (v : ℝ) :
    (∫ d in Ici (0:ℝ),conditionalDensity k (d-v))=exp (1-exp (-k*v)) := by
  let F (d : ℝ) := 1-exp (1-exp (k*(d-v)))
  have hd (d : ℝ) : HasDerivAt F (conditionalDensity k (d-v)) d := by
    unfold F conditionalDensity
    have h := (((((hasDerivAt_id d).sub_const v).const_mul k).exp.const_sub 1).exp.const_sub 1)
    convert h using 1
    · rfl
    · simp only [id_eq]
      rw [show k*(d-v)+1-exp (k*(d-v))=k*(d-v)+(1-exp (k*(d-v))) by ring,exp_add]
      ring
  have ht : Tendsto F atTop (𝓝 1) := by
    have hshift : Tendsto (fun d : ℝ ↦ d-v) atTop atTop := tendsto_atTop_add_const_right atTop (-v) tendsto_id
    have he := tendsto_exp_atTop.comp (hshift.const_mul_atTop hk)
    have hh : Tendsto (fun d : ℝ ↦ 1-exp (k*(d-v))) atTop atBot :=
      tendsto_atBot_add_const_left atTop 1 (tendsto_neg_atTop_atBot.comp he)
    simpa [F,Function.comp_def] using (tendsto_exp_atBot.comp hh).const_sub 1
  rw [integral_Ici_eq_integral_Ioi]
  have H := integral_Ioi_of_hasDerivAt_of_nonneg (a:=0) (hd 0).continuousAt.continuousWithinAt
    (fun x _ ↦ hd x) (fun x _ ↦ (conditionalDensity_bound hk _).1.le) ht
  simpa [F,neg_mul] using H

theorem bulk_sq {q : ℝ×ℝ} (ha : 0<a) (hk : 0<q.1) (hv : q.2≤0) :
    Integrable (fun d ↦ (ratio a (fun y ↦ bulkUpper y q) d)^2) (conditionalLaw a) ∧
    (∫ d,(ratio a (fun y ↦ bulkUpper y q) d)^2 ∂conditionalLaw a)=exp (1-exp (-q.1*q.2)) := by
  have he (d : ℝ) (hd : d∈Ici (0:ℝ)) :
      exp (truthLog a d)*(ratio a (fun y ↦ bulkUpper y q) d)^2=conditionalDensity q.1 (d-q.2) := by
    unfold ratio
    rw [← exp_nat_mul,← exp_add]
    norm_num
    rw [show ∀ L T : ℝ,T+2*((L-T)/2)=L from fun _ _ ↦ by ring]
    unfold bulkUpper loss
    rw [max_eq_left (sub_nonneg.mpr (hv.trans hd))]
    rw [show log q.1+(q.1*(d-q.2)+1-exp (q.1*(d-q.2)))=truthLog q.1 (d-q.2) by unfold truthLog; ring]
    exact exp_truthLog hk _
  have hI : IntegrableOn (fun d ↦ conditionalDensity q.1 (d-q.2)) (Ici 0) :=
    Integrable.of_integral_ne_zero (by rw [density_tail hk]; exact exp_ne_zero _)
  have he' : (fun d ↦ exp (truthLog a d)*(ratio a (fun y ↦ bulkUpper y q) d)^2) =ᵐ[volume.restrict (Ici 0)] fun d ↦ conditionalDensity q.1 (d-q.2) := by
    filter_upwards [ae_restrict_mem measurableSet_Ici] with d hd
    exact he d hd
  refine ⟨(integrable_density ha _).2 (hI.congr he'.symm),?_⟩
  rw [integral_density ha,integral_congr_ae he',density_tail hk]

theorem ratio_bulk_integrable {q : ℝ×ℝ} (ha : 0<a) (hk : 0<q.1) :
    Integrable (ratio a (fun y ↦ bulkUpper y q)) (conditionalLaw a) := by
  apply ((half_root_integrable ha).const_mul (exp (log q.1/2))).mono'
    (ratio_measurable (bulk_cont q) a).aestronglyMeasurable
  apply ae_of_all
  intro d
  unfold ratio
  rw [Real.norm_of_nonneg (exp_pos _).le]
  simp only [← exp_add]
  exact exp_le_exp.mpr (by linarith [bulk_log_upper (q:=q) d])

theorem strict_bulk_gap {q : ℝ×ℝ} (ha : 0<a) (hk : 0<q.1) (hv : q.2≤0) (hne : q≠(a,0)) :
    (∫ d,ratio a (fun y ↦ bulkUpper y q) d ∂conditionalLaw a)<1 := by
  let _ := conditionalLaw_probability ha
  have h := bulk_sq ha hk hv
  have hnorm : exp (1-exp (-q.1*q.2))≤1 := exp_le_one_iff.mpr
    (by apply sub_nonpos.mpr; apply one_le_exp_iff.mpr; exact mul_nonneg_of_nonpos_of_nonpos (neg_nonpos.mpr hk.le) hv)
  apply LocalRootExtended.ratio_integral_lt_one (ratio_bulk_integrable ha hk) h.1 (h.2.trans_le hnorm)
  intro he
  have hEq : (∫ d,(ratio a (fun y ↦ bulkUpper y q) d)^2 ∂conditionalLaw a)=1 := by
    rw [integral_congr_ae (show (fun d ↦ (ratio a (fun y ↦ bulkUpper y q) d)^2) =ᵐ[conditionalLaw a] fun _ ↦ 1 by
      filter_upwards [he] with d hd
      simp [hd])]
    simp
  have hV : q.2=0 := by
    have H := exp_injective (h.2.symm.trans hEq |>.trans exp_zero.symm)
    have H' : exp (-q.1*q.2)=exp 0 := by rw [exp_zero]; linarith
    have hh := exp_injective H'
    exact (mul_eq_zero.mp hh).resolve_left (neg_ne_zero.mpr hk.ne')
  have hK : q.1≠a := fun h ↦ hne (Prod.ext h hV)
  have h0 : ratio a (fun y ↦ bulkUpper y q) 0≠1 := by
    intro hh
    unfold ratio bulkUpper loss truthLog at hh
    simp only [hV,sub_zero,max_self,mul_zero,exp_zero,add_zero,zero_add,sub_self] at hh
    rw [← exp_zero] at hh
    have H := exp_injective hh
    exact hK (log_injOn_pos hk ha (by linarith : log q.1=log a))
  have hc : Continuous (ratio a (fun y ↦ bulkUpper y q)) :=
    continuous_exp.comp (((bulk_cont q).sub (truthLog_continuous a)).div_const 2)
  have hnot : ∀ᶠ d : ℝ in 𝓝 0,ratio a (fun y ↦ bulkUpper y q) d≠1 :=
    hc.continuousAt.eventually_ne h0
  obtain ⟨δ,hδ,hD⟩ := Metric.mem_nhds_iff.mp hnot
  have hsub : Ioo (0:ℝ) δ⊆{d | ¬ratio a (fun y ↦ bulkUpper y q) d=1} := by
    intro d hd
    exact hD (by simpa [Metric.mem_ball,Real.dist_eq,abs_of_pos hd.1] using hd.2)
  have hnull : conditionalLaw a {d | ¬ratio a (fun y ↦ bulkUpper y q) d=1}=0 := by exact ae_iff.mp he
  exact (window_pos ha le_rfl hδ).ne' (le_antisymm ((measure_mono hsub).trans hnull.le) bot_le)

#print axioms strict_bulk_gap


noncomputable def safeBulk (lo hi : ℝ) (y : ℝ) (q : ℝ×ℝ) :=
  bulkUpper y (max lo (min hi q.1),q.2)

theorem safe_eq {lo hi : ℝ} {q : ℝ×ℝ} (hq : q.1∈Icc lo hi) (y : ℝ) :
    safeBulk lo hi y q=bulkUpper y q := by simp [safeBulk,min_eq_right hq.2,max_eq_right hq.1]

theorem safe_cont {lo hi : ℝ} (hlo : 0<lo) (y : ℝ) : Continuous (safeBulk lo hi y) := by
  let f (q : ℝ×ℝ) := (max lo (min hi q.1),q.2)
  have hc : Continuous f := (continuous_const.max (continuous_const.min continuous_fst)).prodMk continuous_snd
  exact continuous_iff_continuousAt.2 (fun q ↦ (bulk_param_cont (hlo.trans_le (le_max_left _ _)) y).comp hc.continuousAt)

noncomputable def ratioMean (a lo hi : ℝ) (q : ℝ×ℝ) :=
  ∫ d,ratio a (fun y ↦ safeBulk lo hi y q) d ∂conditionalLaw a

theorem ratioMean_cont {lo hi : ℝ} (ha : 0<a) (hlo : 0<lo) (hlh : lo≤hi) :
    Continuous (ratioMean a lo hi) := by
  apply continuous_iff_continuousAt.2
  intro q
  unfold ContinuousAt ratioMean
  apply tendsto_integral_filter_of_dominated_convergence (fun d ↦ exp (log hi/2)*exp (-truthLog a d/2))
  · exact Eventually.of_forall fun z ↦ (ratio_measurable (bulk_cont _) a).aestronglyMeasurable
  · exact Eventually.of_forall fun z ↦ ae_of_all _ fun d ↦ by
      unfold ratio safeBulk
      rw [Real.norm_of_nonneg (exp_pos _).le,← exp_add]
      apply exp_le_exp.mpr
      have H := (bulk_log_upper (q:=(max lo (min hi z.1),z.2)) d).trans
        (log_le_log (hlo.trans_le (le_max_left _ _)) (max_le hlh (min_le_left _ _)))
      linarith
  · exact (half_root_integrable ha).const_mul _
  · apply ae_of_all
    intro d
    exact (continuous_exp.comp (((safe_cont hlo d).sub continuous_const).div_const 2)).continuousAt.tendsto

theorem population_collar {lo hi D e : ℝ} (ha : 0<a) (hlo : 0<lo) (hlh : lo≤hi) (hD : 0<D) (he : 0<e) :
    ∃ ε>0,∀ q∈Icc lo hi ×ˢ Icc (-D) 1, e≤dist q (a,0) → q.2≤ε →
       ratioMean a lo hi q<1 := by
  let K : Set (ℝ×ℝ) := Icc lo hi ×ˢ Icc (-D) 1
  let A := K∩{q | e≤dist q (a,0)}∩{q | 1≤ratioMean a lo hi q}
  have hA : IsCompact A := ((isCompact_Icc.prod isCompact_Icc).inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))).inter_right
    (isClosed_le continuous_const (ratioMean_cont ha hlo hlh))
  have hpos (q : ℝ×ℝ) (hq : q∈A) : 0<q.2 := by
    by_contra! hv
    have hne : q≠(a,0) := fun h ↦ by
      have H : e≤dist q (a,0) := hq.1.2
      rw [h,dist_self] at H
      linarith
    have hgap := strict_bulk_gap ha (hlo.trans_le hq.1.1.1.1) hv hne
    have H := hq.2
    change 1≤ratioMean a lo hi q at H
    unfold ratioMean at H
    simp_rw [safe_eq hq.1.1.1] at H
    linarith
  by_cases hne : A.Nonempty
  · obtain ⟨q,hq,hmin⟩ := hA.exists_isMinOn hne continuous_snd.continuousOn
    refine ⟨q.2/2,half_pos (hpos q hq),?_⟩
    intro p hp hdist hv
    by_contra! hbad
    have H := hmin (show p∈A from ⟨⟨hp,hdist⟩,hbad⟩)
    change q.2≤p.2 at H
    linarith [hpos q hq]
  · refine ⟨1,one_pos,fun q hq hd hv ↦ ?_⟩
    by_contra! hbad
    exact hne ⟨q,⟨⟨hq,hd⟩,hbad⟩⟩

/-- Uniform stochastic exclusion of the retained-side bulk profiles
away from the true rate/location, allowing a small positive v collar. -/
theorem bulk_excludes {lo hi D e : ℝ} (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (hlo : 0<lo) (hlh : lo≤hi) (hD : 0<D) (he : 0<e) :
    ∃ ε>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈Icc lo hi ×ˢ Icc (-D) ε,e≤dist q (a,0) →
        (∑ i : Fin n,bulkUpper (s.obs i w) q)<∑ i : Fin n,truthLog a (s.obs i w) := by
  let _ := conditionalLaw_probability ha
  obtain ⟨ε,hε,hsep⟩ := population_collar ha hlo hlh hD he
  let E := min 1 ε
  let K : Set (ℝ×ℝ) := (Icc lo hi ×ˢ Icc (-D) E)∩{q | e≤dist q (a,0)}
  have hK : IsCompact K := (isCompact_Icc.prod isCompact_Icc).inter_right
    (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hne : (0,0)∉K := by intro h; have H := h.1.1.1; linarith
  have hpne (p : ℝ×ℝ) (hp : p∈K) : p≠(0,0) := fun h ↦ hne (h ▸ hp)
  have hpop (q : ℝ×ℝ) (hq : q∈K) : (∫ d,ratio a (fun y ↦ bulkUpper y q) d ∂conditionalLaw a)<1 := by
    have H := hsep q ⟨hq.1.1,⟨hq.1.2.1,hq.1.2.2.trans (min_le_left _ _)⟩⟩ hq.2
      (hq.1.2.2.trans (min_le_right _ _))
    unfold ratioMean at H
    simp_rw [safe_eq hq.1.1] at H
    exact H
  let C := exp (log hi/2)
  have hbound (q : ℝ×ℝ) (hq : q∈K) (d : ℝ) :
      criterion a bulkUpper (0,0) d q≤C*exp (-truthLog a d/2) := by
    rw [criterion,ite_eq_right (hpne q hq)]
    have H : ratio a (fun y ↦ bulkUpper y q) d≤C*exp (-truthLog a d/2) := by
      unfold ratio C
      rw [← exp_add]
      apply exp_le_exp.mpr
      linarith [(bulk_log_upper (q:=q) d).trans (log_le_log (hlo.trans_le hq.1.1.1) hq.1.1.2)]
    linarith
  have H : ∃ δ>0,Excludes P (meanGap s (criterion a bulkUpper (0,0)) (0,0)) K δ := by
    apply compact_excludes_of_continuous s hK subset_rfl hne
    · simp [criterion]
    · simp [criterion]
    · intro q hq
      simpa [criterion,hpne q hq] using (ratio_measurable (bulk_cont q) a).sub_const 1
    · intro q hq
      exact ((ratio_bulk_integrable ha (hlo.trans_le hq.1.1.1)).sub (integrable_const 1)).congr
        (ae_of_all _ fun d ↦ by simp [criterion,hpne q hq])
    · intro d
      have hbc : ContinuousOn (bulkUpper d) K := fun q hq ↦ (bulk_param_cont (hlo.trans_le hq.1.1.1) d).continuousWithinAt
      have hcont : ContinuousOn (fun q ↦ ratio a (fun y ↦ bulkUpper y q) d-1) K := by
        unfold ratio
        exact (continuous_exp.comp_continuousOn ((hbc.sub continuousOn_const).div_const 2)).sub continuousOn_const
      exact hcont.congr (fun q hq ↦ by simp [criterion,hpne q hq])
    · intro q hq
      exact ⟨univ,fun d ↦ C*exp (-truthLog a d/2),isOpen_univ,mem_univ _,
        (half_root_integrable ha).const_mul C,ae_of_all _ fun d p hp ↦ hbound p hp.1 d⟩
    · intro q hq _
      have h₁ : (fun d ↦ criterion a bulkUpper (0,0) d q) = fun d ↦ ratio a (fun y ↦ bulkUpper y q) d-1 := funext fun d ↦ by simp [criterion,hpne q hq]
      have h₂ : (fun d ↦ criterion a bulkUpper (0,0) d (0,0)) = fun _ ↦ 0 := funext fun d ↦ by simp [criterion]
      rw [h₁,h₂,integral_sub (ratio_bulk_integrable ha (hlo.trans_le hq.1.1.1)) (integrable_const 1)]
      simp only [integral_const,probReal_univ,one_smul,smul_zero]
      linarith [hpop q hq]
  obtain ⟨δ,hδ,G,hG,hb⟩ := H
  refine ⟨E,lt_min one_pos hε,G,hG,?_⟩
  intro n w hn hw q hq hd
  have hKq : q∈K := ⟨hq,hd⟩
  have h := hb n w hw q hKq
  have hs : (∑ i : Fin n, (ratio a (fun y ↦ bulkUpper y q) (s.obs i w)-1))<0 := by
    unfold meanGap empiricalMean at h
    simp [criterion,hpne q hKq,smul_eq_mul] at h
    rw [← Fin.sum_univ_eq_sum_range] at h
    by_contra! hbad
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hbad
    linarith [mul_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n)) hbad]
  have hall (i : Fin n) : bulkUpper (s.obs i w) q-truthLog a (s.obs i w)≤
      2*(ratio a (fun y ↦ bulkUpper y q) (s.obs i w)-1) := by
    unfold ratio
    linarith [add_one_le_exp ((bulkUpper (s.obs i w) q-truthLog a (s.obs i w))/2)]
  have hle := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hall i)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hle
  linarith

#print axioms bulk_excludes


/-- Global collar entry at the actual lower-threshold conditional
Weibull law, with no unexplained finite-shape or Gompertz competitors. -/
theorem free_competitors_near (ha : 0<a) (s : IIDSample P (conditionalLaw a))
    (R e : ℝ) (hR : 0<R) (he : 0<e) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n w,0<n → w∈G n → ∀ q∈WeibullClan.chartDomain,
        (∑ i : Fin n,truthLog a (s.obs i w))≤∑ i : Fin n,PGW.logChartDensity (s.obs i w) q →
        R<q.1 ∧ |q.2.1|<e ∧ |q.1*q.2.2-a|<e := by
  obtain ⟨lo,hi,D,hlo,hhi,hD,hpre⟩ := preliminary_collar ha s
  obtain ⟨ε,hε,H,hH,hb⟩ := bulk_excludes ha s hlo (le_max_left lo hi) hD he
  obtain ⟨G,hG,hcol⟩ := hpre R hR ε hε
  refine ⟨fun n ↦ G n∩H n,GenGammaFreePowerConfine.failure_inter hG hH,?_⟩
  intro n w hn hw q hq hwin
  obtain ⟨hb',hk,hv⟩ := hcol n w hn hw.1 q hq hwin
  let p := (q.1*q.2.2,q.2.1)
  have hP : p∈Icc lo (max lo hi) ×ˢ Icc (-D) ε :=
    ⟨⟨hk.1,hk.2.trans (le_max_right _ _)⟩,hv⟩
  have hdist : dist p (a,0)<e := by
    by_contra! hbad
    have H := hb n w hn hw.2 p hP hbad
    have HH := Finset.sum_le_sum (s:=Finset.univ) (fun (i : Fin n) (_ : i∈Finset.univ) ↦ bulk_upper hq (s.obs i w))
    exact H.not_ge (hwin.trans HH)
  rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq,sub_zero,max_lt_iff] at hdist
  exact ⟨hb',hdist.2,hdist.1⟩

#print axioms free_competitors_near
end Asymptotics.LeftPGWThresholdSeparation
