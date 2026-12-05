module
public import Asymptotics.Families.GenGammaHeldLayerSeparation
public import Asymptotics.Families.ExpWeibullInverseLaw
public import Asymptotics.Families.BurrModel
public import Asymptotics.Families.GB2LocalDerivatives
public import Asymptotics.Families.GB2LayerCommon
public import Asymptotics.Families.BetaPrimeGammaFace
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftPowerCompact

noncomputable def ratio (a : ℝ) (L : ℝ→ℝ) (d : ℝ) :=
  exp ((L (-d)-log a+a*d)/2)

theorem ratio_measurable {L : ℝ→ℝ} (hL : Continuous L) (a : ℝ) :
    Measurable (ratio a L) :=
  ((((hL.measurable.comp measurable_neg).sub_const _).add
    (measurable_id.const_mul a)).div_const 2).exp

/-- Strict escape separation for any full-support normalized competitor
against a power truth, after the reflected log-data transformation.
No cross-log integrability assumption is needed. -/
theorem ratio_square {a : ℝ} (ha : 0<a) {L : ℝ→ℝ} (hL : Continuous L)
    (hLi : Integrable (fun y ↦ exp (L y))) (hLn : (∫ y,exp (L y))=1) :
    Integrable (fun d ↦ (ratio a L d)^2) (expMeasure a) ∧
    (∫ d,(ratio a L d)^2 ∂expMeasure a)<1 := by
  let f (d : ℝ) := exp (L (-d))
  have hf : Integrable f := by
    have h := (integrable_comp_mul_left_iff (fun y ↦ exp (L y)) (show (-1:ℝ)≠0 by norm_num)).2
      hLi
    simpa [f] using h
  have hfI : ∫ d,f d=1 := by
    have h := Measure.integral_comp_mul_left (fun y ↦ exp (L y)) (-1)
    simpa [f,hLn] using h
  have hm : Measurable (exponentialPDF a) := (measurable_exponentialPDFReal a).ennreal_ofReal
  have ht : ∀ᵐ d ∂(volume:Measure ℝ), exponentialPDF a d<∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have he : (fun d ↦ (exponentialPDF a d).toReal • (ratio a L d)^2) =
      (Ici (0:ℝ)).indicator f := by
    funext d
    by_cases hd : 0≤d
    · rw [exponentialPDF_of_nonneg hd,ENNReal.toReal_ofReal (by positivity),smul_eq_mul,
        indicator_of_mem (show d∈Ici (0:ℝ) from hd)]
      unfold ratio f
      rw [← exp_nat_mul]
      norm_num
      rw [show 2*((L (-d)-log a+a*d)/2)=
        L (-d)-log a+a*d by ring,
        mul_assoc, ← exp_add]
      rw [show -(a*d)+(L (-d)-log a+a*d)=
        L (-d)-log a by ring,exp_sub,exp_log ha]
      field_simp
    · rw [exponentialPDF_of_neg (lt_of_not_ge hd),
        indicator_of_notMem (show d∉Ici (0:ℝ) from hd)]
      simp
  have hpdf : expMeasure a=volume.withDensity (exponentialPDF a) := rfl
  have hi : Integrable (fun d ↦ (ratio a L d)^2) (expMeasure a) := by
    rw [hpdf,integrable_withDensity_iff_integrable_smul' hm ht,he]
    exact hf.indicator measurableSet_Ici
  refine ⟨hi,?_⟩
  rw [hpdf,integral_withDensity_eq_integral_toReal_smul hm ht,he,integral_indicator measurableSet_Ici]
  have hpos : 0<∫ d in Iio (0:ℝ),f d := by
    rw [← integral_indicator measurableSet_Iio]
    apply (integral_pos_iff_support_of_nonneg (fun d ↦ indicator_nonneg
      (fun _ _ ↦ (exp_pos _).le) _) (hf.indicator measurableSet_Iio)).2
    have hs : (Iio (0:ℝ))⊆Function.support ((Iio (0:ℝ)).indicator f) := by
      intro d hd
      rw [Function.mem_support,indicator_of_mem hd]
      exact (exp_pos _).ne'
    exact (by simp : 0<(volume:Measure ℝ) (Iio 0)).trans_le (measure_mono hs)
  have hsum := integral_add_compl (s:=Ici (0:ℝ)) measurableSet_Ici hf
  rw [compl_Ici,hfI] at hsum
  linarith

theorem ratio_integrable {a : ℝ} (ha : 0<a) {L : ℝ→ℝ} (hL : Continuous L)
    (hLi : Integrable (fun y ↦ exp (L y))) (hLn : (∫ y,exp (L y))=1) :
    Integrable (fun d ↦ ratio a L d) (expMeasure a) := by
  let := isProbabilityMeasure_expMeasure ha
  exact ((memLp_two_iff_integrable_sq (ratio_measurable hL a).aestronglyMeasurable).2
    (ratio_square ha hL hLi hLn).1).integrable (by norm_num)

theorem ratio_gap {a : ℝ} (ha : 0<a) {L : ℝ→ℝ} (hL : Continuous L)
    (hLi : Integrable (fun y ↦ exp (L y))) (hLn : (∫ y,exp (L y))=1) :
    (∫ d,ratio a L d ∂expMeasure a)<1 := by
  let := isProbabilityMeasure_expMeasure ha
  have h := ratio_square ha hL hLi hLn
  apply LocalRootExtended.ratio_integral_lt_one (ratio_integrable ha hL hLi hLn) h.1 h.2.le
  intro he
  have hEq : (∫ d,(ratio a L d)^2 ∂expMeasure a)=1 := by
    rw [integral_congr_ae (show (fun d ↦ (ratio a L d)^2) =ᵐ[expMeasure a] fun _ ↦ 1 by
      filter_upwards [he] with d hd
      simp [hd])]
    simp
  linarith [h.2]


variable {Θ Ω : Type*} [MetricSpace Θ] [SecondCountableTopology Θ] [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]
noncomputable def criterion (a : ℝ) (L : ℝ→Θ→ℝ) (p₀ : Θ) (d : ℝ) (p : Θ) : ℝ := by
  classical
  exact if p=p₀ then 0 else ratio a (fun y ↦ L y p) d-1

theorem compact_log_exclusion {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set Θ} (hK : IsCompact K) {p₀ : Θ} (hp₀ : p₀∉K)
    (L : ℝ→Θ→ℝ)
    (hL : ∀ p∈K,Continuous (fun y ↦ L y p))
    (hLi : ∀ p∈K,Integrable (fun y ↦ exp (L y p)))
    (hLn : ∀ p∈K,(∫ y,exp (L y p))=1)
    (hc : ∀ y,ContinuousOn (L y) K)
    (B : ℝ) (hB : ∀ y p,p∈K → L y p≤B) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,L (-s.obs i ω) p)<∑ i : Fin n,(log a-a*s.obs i ω) := by
  let := isProbabilityMeasure_expMeasure ha
  have hpne (p : Θ) (hp : p∈K) : p≠p₀ := fun h ↦ hp₀ (h ▸ hp)
  have he (p : Θ) (hp : p∈K) (d : ℝ) :
      criterion a L p₀ d p=ratio a (fun y ↦ L y p) d-1 := by
    simp [criterion,hpne p hp]
  let C := exp ((B-log a)/2)
  have hbound (p : Θ) (hp : p∈K) (d : ℝ) :
      criterion a L p₀ d p≤C*exp (a*d/2) := by
    rw [he p hp]
    have hr : ratio a (fun y ↦ L y p) d≤C*exp (a*d/2) := by
      unfold ratio C
      rw [← exp_add]
      exact exp_le_exp.mpr (by linarith [hB (-d) p hp])
    linarith
  have H : ∃ ε>0,Excludes P (meanGap s (criterion a L p₀) p₀) K ε := by
    apply compact_excludes_of_continuous s hK subset_rfl hp₀
    · simp [criterion]
    · simp [criterion]
    · intro p hp
      simpa only [he p hp] using (ratio_measurable (hL p hp) a).sub_const 1
    · intro p hp
      exact ((ratio_integrable ha (hL p hp) (hLi p hp) (hLn p hp)).sub (integrable_const 1)).congr
        (ae_of_all _ fun d ↦ (he p hp d).symm)
    · intro d
      apply ContinuousOn.congr ?_ (fun p hp ↦ he p hp d)
      unfold ratio
      exact (Real.continuous_exp.comp_continuousOn (((hc (-d)).sub continuousOn_const).add
        continuousOn_const |>.div_const 2)).sub continuousOn_const
    · intro p hp
      exact ⟨univ,fun d ↦ C*exp (a*d/2),isOpen_univ,mem_univ _,
        (GenGammaHeldLayerSeparation.half_exp_integrable ha).const_mul C,
        ae_of_all _ fun d q hq ↦ hbound q hq.1 d⟩
    · intro p hp _
      have h₁ : (fun d ↦ criterion a L p₀ d p) = (fun d ↦ ratio a (fun y ↦ L y p) d-1) := funext (he p hp)
      have h₂ : (fun d ↦ criterion a L p₀ d p₀) = fun _ ↦ 0 := by funext d; simp [criterion]
      rw [h₁,h₂,integral_sub (ratio_integrable ha (hL p hp) (hLi p hp) (hLn p hp)) (integrable_const 1)]
      simp only [integral_const,probReal_univ,one_smul,smul_zero]
      linarith [ratio_gap ha (hL p hp) (hLi p hp) (hLn p hp)]
  obtain ⟨ε,hε,G,hG,hb⟩ := H
  refine ⟨G,hG,?_⟩
  intro n ω hn hw p hp
  have h := hb n ω hw p hp
  have hsum : (∑ i : Fin n, (ratio a (fun y ↦ L y p) (s.obs i ω)-1))<0 := by
    unfold meanGap empiricalMean at h
    simp [criterion,hpne p hp,smul_eq_mul] at h
    rw [← Fin.sum_univ_eq_sum_range] at h
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    by_contra! hbad
    simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,mul_one] at hbad
    linarith [mul_nonneg (inv_nonneg.mpr hnR.le) hbad]
  have hall (i : Fin n) : L (-s.obs i ω) p-(log a-a*s.obs i ω)≤
      2*(ratio a (fun y ↦ L y p) (s.obs i ω)-1) := by
    unfold ratio
    linarith [add_one_le_exp ((L (-s.obs i ω) p-log a+a*s.obs i ω)/2)]
  have hle := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hall i)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hle
  linarith

/-- The fixed compact EW competitor sets are now excluded at the actual
power truth, not just at a finite EW interior truth. -/
theorem ew_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set ExpWeibull.Param} (hK : IsCompact K) (hKD : K⊆WeibullClan.chartDomain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,ExpWeibull.logChartDensity (-s.obs i ω) p)<
        ∑ i : Fin n,(log a-a*s.obs i ω) := by
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=fun q : ExpWeibull.Param ↦ q.1*q.2.2)
    (by fun_prop : Continuous fun q : ExpWeibull.Param ↦ q.1*q.2.2).continuousOn
  apply compact_log_exclusion ha s hK (p₀:=(0,0,0)) (by intro h; have := (hKD h).1; norm_num at this)
    ExpWeibull.logChartDensity
    (fun q _ ↦ ExpWeibull.logChartDensity_continuous q)
    (fun q hq ↦ ExpWeibull.logChartDensity_integrable (hKD hq).1 (hKD hq).2)
    (fun q hq ↦ ExpWeibull.logChartDensity_integral (hKD hq).1 (hKD hq).2)
    (fun y ↦ (WeibullClan.expweibull_chart_continuousOn y).mono hKD) (log (max 1 B))
  intro y q hq
  have h := ExpWeibull.logChartDensity_upper (hKD hq).2 y
  rw [← log_mul (hKD hq).1.ne' (hKD hq).2.ne'] at h
  exact h.trans (log_le_log (mul_pos (hKD hq).1 (hKD hq).2)
    ((hB ⟨q,hq,rfl⟩).trans (le_max_right _ _)))

#print axioms ew_compact

/-- The inverse-Weibull escape is uniformly separated over every
compact positive-rate log-scale rectangle at power truth. -/
theorem inverse_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set (ℝ×ℝ)} (hK : IsCompact K) (hKD : K⊆ExpWeibull.inverseDomain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,ExpWeibull.inverseLog (-s.obs i ω) p)<
        ∑ i : Fin n,(log a-a*s.obs i ω) := by
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=Prod.fst) continuous_fst.continuousOn
  apply compact_log_exclusion ha s hK (p₀:=(0,0))
    (by intro h; have H : 0<(0:ℝ) := hKD h; exact (lt_irrefl 0) H)
    ExpWeibull.inverseLog (fun q _ ↦ ExpWeibull.inverseLog_continuous q)
    (fun q hq ↦ ExpWeibull.inverseLog_integrable (hKD hq))
    (fun q hq ↦ ExpWeibull.inverseLog_integral (hKD hq))
    (fun y ↦ (ExpWeibull.inverseLog_continuousOn y).mono hKD) (log (max 1 B))
  intro y q hq
  have hk : 0<q.1 := hKD hq
  have H := ExpWeibull.inverseLog_upper (hKD hq) y
  exact (H.trans (by nlinarith [mul_nonneg hk.le (abs_nonneg (y-q.2))])).trans
    (log_le_log hk ((hB ⟨q,hq,rfl⟩).trans (le_max_right _ _)))

/-- All finite compact GB2 competitors leak mass outside the power
support and are therefore uniformly inferior. -/
theorem gb2_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set GB2.Parameter} (hK : IsCompact K) (hKD : K⊆GB2.domain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n,GB2.logDensity (-s.obs i ω) p)<
        ∑ i : Fin n,(log a-a*s.obs i ω) := by
  obtain ⟨B,hB⟩ := hK.bddAbove_image (f:=fun q : GB2.Parameter ↦ q 0*q 1)
    ((PiLp.continuous_apply 2 _ 0).mul (PiLp.continuous_apply 2 _ 1)).continuousOn
  have hI (q : GB2.Parameter) (hq : q∈K) : Integrable (fun y ↦ exp (GB2.logDensity y q)) :=
    GB2LogLaw.integrable_exp_logDensity _ (hKD hq).1 (hKD hq).2.1 (hKD hq).2.2.1
  have hN (q : GB2.Parameter) (hq : q∈K) : (∫ y,exp (GB2.logDensity y q))=1 := by
    have H := GB2LogLaw.density_normalized (log (q 3)) (hKD hq).1 (hKD hq).2.1 (hKD hq).2.2.1
    change (∫⁻ y,ENNReal.ofReal (exp (GB2.logDensity y q)))=1 at H
    rw [← ofReal_integral_eq_lintegral_ofReal (hI q hq) (ae_of_all _ fun _ ↦ (exp_pos _).le)] at H
    exact (ENNReal.ofReal_eq_one.mp H)
  apply compact_log_exclusion ha s hK (p₀:=0)
    (by intro h; have H := (hKD h).1; simp at H)
    GB2.logDensity (fun q _ ↦ GB2LogLaw.continuous_logDensity _ _ _ _)
    hI hN (fun y q hq ↦ (GB2.hasFDerivAt_logDensity (hKD hq) y).continuousAt.continuousWithinAt)
    (log (max 1 B))
  intro y q hq
  exact (GB2.logDensity_le_tail_rates (hKD hq) y).1.trans
    (log_le_log (mul_pos (hKD hq).1 (hKD hq).2.1) ((hB ⟨q,hq,rfl⟩).trans (le_max_right _ _)))

#print axioms inverse_compact
#print axioms gb2_compact

noncomputable def inverseBurrChart (p : ℝ×ℝ×ℝ) : GB2.Parameter :=
  WithLp.toLp 2 ![p.2.1,p.1,1,exp p.2.2]

theorem inverseBurrChart_mem {p : ℝ×ℝ×ℝ} (hp : p∈Burr.domain) :
    inverseBurrChart p∈GB2.domain := ⟨hp.2.1,hp.1,by change 0<(1:ℝ); norm_num,exp_pos _⟩

theorem inverseBurr_log {p : ℝ×ℝ×ℝ} (hp : p∈Burr.domain) (y : ℝ) :
    UnivariateML.ShapeFacesInverseBurr.logDensity p.1 p.2.1 (exp p.2.2) (exp y)+y =
      GB2.logDensity y (inverseBurrChart p) := by
  have hk : 0<p.1 := hp.1
  have hb : 0<p.2.1 := hp.2.1
  rw [GB2LayerCommon.invburr_split hk hb (exp_pos _) (exp_pos _)]
  unfold GB2.logDensity inverseBurrChart
  change _=GB2LogLaw.logDensity (log (exp p.2.2)) p.2.1 p.1 1 y
  rw [log_exp,GB2LayerCommon.power_split,show UnivariateML.Beta.logBeta (p.1,1) = -log p.1 by
      rw [show UnivariateML.Beta.logBeta (p.1,1)=UnivariateML.Beta.logBeta (1,p.1) by unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer; rw [mul_comm (Gamma p.1),add_comm p.1],GammaFace.logBeta_one hk],
    log_div (exp_ne_zero _) (exp_ne_zero _),log_exp,log_exp,
    log_mul hk.ne' hb.ne']
  ring

/-- Physical inverse Burr finite competitors, with positive shape/power
and real log scale, transferred to the fixed compact GB2 exclusion. -/
theorem invburr_compact {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {K : Set (ℝ×ℝ×ℝ)} (hK : IsCompact K) (hKD : K⊆Burr.domain) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ p∈K,
      (∑ i : Fin n, (UnivariateML.ShapeFacesInverseBurr.logDensity p.1 p.2.1
        (exp p.2.2) (exp (-s.obs i ω))-s.obs i ω))<
        ∑ i : Fin n,(log a-a*s.obs i ω) := by
  have hc : Continuous inverseBurrChart := by unfold inverseBurrChart; fun_prop
  obtain ⟨G,hG,hb⟩ := gb2_compact ha s (hK.image hc)
    (show inverseBurrChart '' K ⊆ GB2.domain from by
      rintro _ ⟨p,hp,rfl⟩; exact inverseBurrChart_mem (hKD hp))
  refine ⟨G,hG,?_⟩
  intro n w hn hw p hp
  have H := hb n w hn hw (inverseBurrChart p) ⟨p,hp,rfl⟩
  simp_rw [← inverseBurr_log (hKD hp),← sub_eq_add_neg] at H
  exact H

#print axioms invburr_compact
end Asymptotics.LeftPowerCompact
