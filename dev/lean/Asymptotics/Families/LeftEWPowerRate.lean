module

public import Asymptotics.Families.LeftEWPowerCollar
public import Asymptotics.Families.PowerLayerContactClearance
import all UnivariateML.Family.EVExpWeibull

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWPowerRate
open LeftPowerCollar LeftEWPowerCollar WeibullClan ExpWeibull
open UnivariateML.EVExpWeibull
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At any fixed distinct block, an endpoint bounded below the sample
maximum is incompatible with a competitive large-shape profile. -/
theorem endpoint_block {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (hy : ∃ i j,y i≠y j)
    {ε : ℝ} (hε : 0<ε) (V : ℝ) :
    ∀ᶠ b : ℝ in atTop,∀ q∈chartDomain,q.1=b → q.2.1≤maxObs y-ε →
      (∑ i,logChartDensity (y i) q)<V := by
  let m := minObs y
  let D := maxObs y-m
  let d (i : Fin n) := y i-m
  obtain ⟨j,hj⟩ := minObs_attained hn y
  obtain ⟨l,hl⟩ := maxObs_attained hn y
  have hj' : d j=0 := sub_eq_zero.mpr hj
  have hl' : d l=D := by unfold D d; rw [hl]
  have hD : 0<D := by
    by_contra! h
    obtain ⟨i,k,hne⟩ := hy
    have hi := minObs_le y i
    have hi' := le_maxObs y i
    have hk := minObs_le y k
    have hk' := le_maxObs y k
    unfold D m at h
    exact hne (by linarith)
  obtain ⟨C,hC,hbound⟩ := max_time_bound hD hj' hl' V
  have hlarge : ∀ᶠ b : ℝ in atTop,C*b<exp (b*ε) := by
    filter_upwards [eventually_gt_atTop (max 1 (2*C/ε^2))] with b hb
    have hbp : 0<b := zero_lt_one.trans_le ((le_max_left _ _).trans hb.le)
    have H := pow_div_factorial_le_exp (b*ε) (mul_nonneg hbp.le hε.le) 2
    norm_num at H
    have h := (div_lt_iff₀ (sq_pos_of_pos hε)).mp ((le_max_right _ _).trans_lt hb)
    nlinarith only [H,mul_lt_mul_of_pos_right h hbp]
  filter_upwards [hbound,hlarge,eventually_gt_atTop (0:ℝ)] with b hb hb' hb0 q hq hqb hqv
  by_contra! h
  let x : Fin n→ℝ := fun i ↦ exp (y i)
  let u := exp (b*(m-q.2.1))
  have hu : 0<u := exp_pos _
  have H := exponent_profile (x:=x) hn (fun i ↦ exp_pos _) (b:=b) (m:=m) (a:=exp q.2.1) (exp_pos _)
  simp only [x,log_exp] at H
  have H' := H.2.2 q.2.2 hq.2
  rw [H.2.1] at H'
  have hs := expweibull_log_sum hq y
  change (∑ i,logChartDensity (y i) q)=UnivariateML.ShapeFacesExpWeibull.logLik x q.1 (exp q.2.1) q.2.2+∑ i,y i at hs
  rw [hqb] at hs
  have hv : V≤jointProfile d b u := by linarith
  have hU := hb u hu hv
  have hT : times d b u l=exp (b*(maxObs y-q.2.1)) := by
    unfold times u d
    rw [← exp_add,hl]
    congr 1
    ring
  rw [hT] at hU
  have hL := exp_le_exp.mpr (mul_le_mul_of_nonneg_left (show ε≤maxObs y-q.2.1 by linarith) hb0.le)
  exact (not_lt_of_ge (hL.trans hU)) hb'

theorem endpoint_excludes {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {ε : ℝ} (hε : 0<ε) :
    ∃ B>0,∃ δ>0,Excludes P (meanGap s (logComparison a logChartDensity (0,0,0)) (0,0,0))
      {q∈chartDomain | B≤q.1 ∧ q.2.1≤ -ε} δ := by
  letI := isProbabilityMeasure_expMeasure ha
  let ν := expMeasure a
  let μ := Measure.pi (fun _ : Fin 2 ↦ ν)
  let D := {q∈chartDomain | q.2.1≤ -ε}
  let T := log a-1
  let f (x : ℝ×ℝ) := GenGamma.spike (x.2-x.1)
  let upper (d : Fin 2→ℝ) := 2*pairAverage f d
  let ℓ (d : Fin 2→ℝ) (q : ExpWeibull.Param) := ∑ i,logChartDensity (-d i) q
  let S : Set (Fin 2→ℝ) := {d | d 0≤ε/2}
  have hS : MeasurableSet S := measurableSet_le (measurable_pi_apply 0) measurable_const
  have hμS : 0<μ.real S := by
    have he : μ.real S=ν.real (Iic (ε/2)) := by
      unfold Measure.real
      rw [← (measurePreserving_eval (fun _ : Fin 2 ↦ ν) 0).map_eq,
        Measure.map_apply (measurable_pi_apply 0) measurableSet_Iic]
      rfl
    rw [he]
    exact GenGammaFreePowerConfine.left_mass ha (half_pos hε)
  have hf : Measurable f := GenGamma.spike_measurable.comp (measurable_snd.sub measurable_fst)
  have hui : Integrable upper μ := (pairAverage_integrable hf (pair_spike ha)).const_mul 2
  have hum : Measurable upper := (pairAverage_measurable hf).const_mul 2
  let C := (|∫ d,upper d ∂μ|+2*|T|+1)/μ.real S
  have hC : 0<C := div_pos (by positivity) hμS
  let floor (d : Fin 2→ℝ) := upper d-C*S.indicator (fun _ ↦ 1) d
  have hfm : Measurable floor := hum.sub ((measurable_const.indicator hS).const_mul C)
  have hfi : Integrable floor μ := hui.sub (((integrable_const 1).indicator hS).const_mul C)
  have hgap : (∫ d,floor d ∂μ)<2*T := by
    unfold floor
    rw [integral_sub hui (((integrable_const 1).indicator hS).const_mul C)]
    have H : (∫ d,C*S.indicator (fun _ ↦ (1:ℝ)) d ∂μ)=C*μ.real S := by
      rw [integral_const_mul,integral_indicator hS,setIntegral_const,smul_eq_mul,mul_one]
    rw [H]
    have he : C*μ.real S=|∫ d,upper d ∂μ|+2*|T|+1 := by unfold C; field_simp
    rw [he]
    linarith [le_abs_self (∫ d,upper d ∂μ),neg_abs_le T]
  have hbound : ∀ᵐ d ∂μ,∀ q∈D,ℓ d q≤upper d := by
    filter_upwards [block_ae_injective (n:=2) (fun d ↦ atomless (a:=a) d)] with d hd
    intro q hq
    have hcn : ConcaveOn ℝ univ (fun d ↦ logChartDensity (-d) q) := by
      refine ⟨convex_univ,?_⟩
      intro x _ y _ a b ha hb hab
      have H := (logChartDensity_concave hq.1.2.le).2 (mem_univ (-x)) (mem_univ (-y)) ha hb hab
      simp only [smul_eq_mul] at H ⊢
      convert H using 1 <;> ring_nf
    have hI : Integrable (fun d ↦ exp (logChartDensity (-d) q)) := by
      simpa using (integrable_comp_mul_left_iff (fun y ↦ exp (logChartDensity y q)) (show (-1:ℝ)≠0 by norm_num)).mpr
        (logChartDensity_integrable hq.1.1 hq.1.2)
    have hN : (∫ d,exp (logChartDensity (-d) q))=1 := by
      simpa [logChartDensity_integral hq.1.1 hq.1.2] using Measure.integral_comp_mul_left (fun y ↦ exp (logChartDensity y q)) (-1)
    have H := concave_log_block_bound hcn ((logChartDensity_continuous q).comp continuous_neg) hI hN (by decide : 2≤2) d hd
    unfold ℓ upper pairAverage f at *
    norm_num at *
    linarith
  have hlim : ∀ᵐ d ∂μ,∀ e>0,∃ W∈𝓝 (0:ℝ),∀ q∈D∩(fun q ↦ q.1⁻¹)⁻¹' W,ℓ d q≤floor d+e := by
    filter_upwards [hbound,block_ae_injective (n:=2) (fun d ↦ atomless (a:=a) d)] with d hd hd'
    intro e he
    by_cases h : d∈S
    · let y (i : Fin 2) := -d i
      have hy : ∃ i j,y i≠y j := ⟨0,1,fun h ↦ (by decide : (0:Fin 2)≠1) (hd' (neg_injective h))⟩
      obtain ⟨B,hB⟩ := eventually_atTop.mp (endpoint_block (by decide : 0<2) y hy (half_pos hε) (floor d+e))
      let B' := max 1 B
      have hB' : 0<B' := zero_lt_one.trans_le (le_max_left _ _)
      refine ⟨Iio (B')⁻¹,Iio_mem_nhds (inv_pos.mpr hB'),?_⟩
      intro q hq
      have hqB : B≤q.1 := (le_max_right 1 B).trans ((inv_lt_inv₀ hq.1.1.1 hB').mp hq.2).le
      have hmax : -(ε/2)≤maxObs y := by
        have H : d 0≤ε/2 := h
        exact (neg_le_neg H).trans (le_maxObs y 0)
      have H := hB q.1 hqB q hq.1.1 rfl (by linarith [hq.1.2,hmax])
      exact H.le
    · refine ⟨univ,univ_mem,?_⟩
      intro q hq
      have H := hd q hq.1
      unfold floor
      rw [indicator_of_notMem h,mul_zero,sub_zero]
      linarith
  have hme (q : ExpWeibull.Param) (_ : q∈D) : Measurable (fun d ↦ ℓ d q) :=
    Finset.measurable_fun_sum _ fun i _ ↦ (logChartDensity_continuous q).measurable.comp (measurable_pi_apply i).neg
  have hce (d : Fin 2→ℝ) : ContinuousOn (ℓ d) D :=
    continuousOn_finsetSum _ fun i _ ↦ (expweibull_chart_continuousOn (-d i)).mono fun _ h ↦ h.1
  obtain ⟨W,g,hW,hW0,hgm,hgi,hgb,hg⟩ :=
    exists_integrable_neighborhood_envelope (ν:=μ) (domain:=D) (embed:=fun q ↦ q.1⁻¹)
      hme hce hfm hfi hui hbound hlim hgap
  obtain ⟨r,hr,hrW⟩ := Metric.isOpen_iff.mp hW 0 hW0
  let B := 2/r
  have hB : 0<B := div_pos (by norm_num) hr
  refine ⟨B,hB,?_⟩
  apply excludes_of_block_envelope s (by decide : 0<2)
    (show Measurable (fun d ↦ logComparison a logChartDensity (0,0,0) d (0,0,0)) by simp [logComparison]; fun_prop)
    (show Integrable (fun d ↦ logComparison a logChartDensity (0,0,0) d (0,0,0)) ν by simpa [logComparison] using truth_integrable ha)
    hgm hgi ?_ ?_
  · filter_upwards [hgb] with d hd
    intro q hq
    have hne : q≠(0,0,0) := by intro h; have H := hq.1.1; rw [h] at H; norm_num at H
    unfold finLogLikelihood
    simp only [logComparison,if_neg hne]
    apply hd q
    refine ⟨⟨hq.1,hq.2.2⟩,hrW ?_⟩
    rw [Metric.mem_ball,Real.dist_eq,sub_zero,abs_of_pos (inv_pos.mpr hq.1.1)]
    have H : r⁻¹<B := by unfold B; rw [← one_div]; exact div_lt_div_of_pos_right (by norm_num) hr
    simpa using (inv_lt_inv₀ hq.1.1 (inv_pos.mpr hr)).mpr (H.trans_le hq.2.1)
  · simpa [logComparison,truth_mean ha,T] using hg

theorem strict_bulk (y : ℝ) {q : ExpWeibull.Param} (hq : q∈chartDomain) :
    logChartDensity y q<log (q.1*q.2.2)+q.1*q.2.2*(y-q.2.1) := by
  have H := ExpWeibullLayer.strict_bulk hq.1 (exp_pos q.2.1) hq.2 (exp_pos y)
  simp only [log_div (exp_ne_zero _) (exp_ne_zero _),log_exp] at H
  have h := expweibull_log_sum hq (fun _ : Fin 1 ↦ y)
  rw [← ExpWeibull.sum_logDensity_eq (fun _ : Fin 1 ↦ exp y) (q.1,exp q.2.1,q.2.2)] at h
  simp only [Fin.sum_univ_one] at h
  change logChartDensity y q=ExpWeibull.logDensity (exp y) (q.1,exp q.2.1,q.2.2)+y at h
  linarith

theorem free_competitors_near {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (ε R₀ : ℝ) (hε : 0<ε) (hR₀ : 0<R₀) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ q∈chartDomain,
      (∑ i : Fin n,(log a-a*s.obs i ω))≤∑ i : Fin n,logChartDensity (-s.obs i ω) q →
      R₀<q.1 ∧ |q.2.1|<ε ∧ |q.1*q.2.2-a|<ε := by
  let L := log a-2
  let a₀ := exp L
  let c₀ := (4*a)⁻¹
  let a₁ := (|L|+|log c₀|+1)/c₀
  have ha₀ : 0<a₀ := exp_pos _
  have hc₀ : 0<c₀ := by unfold c₀; positivity
  have ha₁ : 0<a₁ := by unfold a₁; positivity
  obtain ⟨c,hc,hgap⟩ := TrGammaHeldLayerRate.bulk_gap ha ha₀ hε (a₁:=a₁)
  let t := min ε (min (1/(4*a)) (c/(4*a₁)))
  let e := min (1/(4*a)) (min (c/(4*(a+a₁))) (a₀*ε/(4*(a+a₁))))
  have ht : 0<t := lt_min hε (lt_min (by positivity) (by positivity))
  have he : 0<e := lt_min (by positivity) (lt_min (by positivity) (by positivity))
  obtain ⟨B,hB,δ,hδ,G,hG,hGb⟩ := endpoint_excludes ha s ht
  obtain ⟨d,hd,H,hH,hHb⟩ := bounded_shape_excludes ha s (max B R₀)
  obtain ⟨J,hJ,hmean⟩ := GenGammaFreePowerConfine.mean_event ha s he
  refine ⟨fun n ↦ (G n∩H n)∩J n,GenGammaFreePowerConfine.failure_inter
    (GenGammaFreePowerConfine.failure_inter hG hH) hJ,?_⟩
  intro n ω hn hω q hq hwin
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hne : q≠(0,0,0) := by intro h; have H := hq.1; rw [h] at H; norm_num at H
  have Hwin : meanGap s (logComparison a logChartDensity (0,0,0)) (0,0,0) n ω q≤0 := by
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    have h1 (x : ℝ) : logComparison a logChartDensity (0,0,0) x (0,0,0)=log a-a*x := by simp [logComparison]
    have h2 (x : ℝ) : logComparison a logChartDensity (0,0,0) x q=logChartDensity (-x) q := by simp [logComparison,hne]
    simp_rw [h1,h2,← Fin.sum_univ_eq_sum_range]
    exact sub_nonpos.mpr (mul_le_mul_of_nonneg_left hwin (inv_nonneg.mpr hnR.le))
  have hb : max B R₀<q.1 := by
    by_contra! h
    linarith [hHb n ω hω.1.2 q ⟨hq,h⟩]
  have hv : -t<q.2.1 := by
    by_contra! h
    linarith [hGb n ω hω.1.1 q ⟨hq,(le_max_left _ _).trans hb.le,h⟩]
  let A := q.1*q.2.2
  have hA : 0<A := mul_pos hq.1 hq.2
  let m := (∑ i : Fin n,s.obs i ω)/(n:ℝ)
  have hm : empiricalMean s id n ω=m := by unfold empiricalMean m; rw [← Fin.sum_univ_eq_sum_range]; simp [smul_eq_mul,div_eq_mul_inv,mul_comm]
  have hdev := (hmean n ω hω.2).2
  rw [hm] at hdev
  have H := Finset.sum_le_sum (fun i : Fin n ↦ fun (_ : i∈Finset.univ) ↦ (strict_bulk (-s.obs i ω) hq).le)
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum,Finset.sum_neg_distrib] at H hwin
  change (n:ℝ)*log a-a*(∑ i : Fin n,s.obs i ω)≤_ at hwin
  have hmul : m*(n:ℝ)=∑ i : Fin n,s.obs i ω := div_mul_cancel₀ _ hnR.ne'
  have hfit : log a-a*m≤log A-A*(m+q.2.1) := by
    apply le_of_mul_le_mul_left (a:=(n:ℝ)) _ hnR
    dsimp [A] at *
    rw [← hmul] at H hwin
    nlinarith only [H,hwin]
  have ht0 : t≤1/(4*a) := (min_le_right _ _).trans (min_le_left _ _)
  have he0 : e≤1/(4*a) := min_le_left _ _
  have hmv : a⁻¹/2≤m+q.2.1 := by
    have H := (abs_lt.mp hdev).1
    have heq : 1/(4*a)=a⁻¹/4 := by field_simp
    rw [heq] at ht0 he0
    linarith
  have hL : L≤log a-a*m := by
    have H := (abs_lt.mp hdev).2
    have hm' : m≤a⁻¹+1/(4*a) := by linarith
    have H' := mul_le_mul_of_nonneg_left hm' ha.le
    have heq : a*(a⁻¹+1/(4*a))=5/4 := by field_simp <;> norm_num
    rw [heq] at H'
    unfold L
    linarith
  have hAlo : a₀≤A := by
    unfold a₀
    rw [← exp_log hA]
    apply exp_le_exp.mpr
    nlinarith only [hL,hfit,mul_nonneg hA.le (show 0≤m+q.2.1 from (by positivity : 0≤a⁻¹/2).trans hmv)]
  have hAhi : A≤a₁ := by
    have H := log_le_sub_one_of_pos (mul_pos hA hc₀)
    rw [log_mul hA.ne' hc₀.ne'] at H
    have H' := mul_le_mul_of_nonneg_left hmv hA.le
    have heq : a⁻¹/2=2*c₀ := by unfold c₀; field_simp <;> norm_num
    rw [heq] at H'
    unfold a₁
    exact (le_div_iff₀ hc₀).mpr (by nlinarith only [H,H',hL,hfit,neg_abs_le L,neg_abs_le (log c₀)])
  have hG : A/a-1-log (A/a)≤(a-A)*(m-a⁻¹)-A*q.2.1 := by
    rw [log_div hA.ne' ha.ne']
    have heq := mul_inv_cancel₀ ha.ne'
    rw [div_eq_mul_inv]
    nlinarith only [hfit,heq]
  have hG0 : 0≤A/a-1-log (A/a) := by linarith [log_le_sub_one_of_pos (div_pos hA ha)]
  have hEm : (a-A)*(m-a⁻¹)≤(a+a₁)*e := by
    have h1 : |a-A|≤a+a₁ := (abs_sub a A).trans (by rw [abs_of_pos ha,abs_of_pos hA]; linarith)
    have H := mul_le_mul h1 hdev.le (abs_nonneg _) (by positivity : 0≤a+a₁)
    rw [← abs_mul] at H
    exact (le_abs_self _).trans H
  have hT : -A*q.2.1≤a₁*t := by
    have H := mul_le_mul_of_nonneg_left (show -q.2.1≤t by linarith) hA.le
    have H' := mul_le_mul_of_nonneg_right hAhi ht.le
    nlinarith
  have htc : a₁*t≤c/4 := by
    have H := (min_le_right ε _).trans (min_le_right (1/(4*a)) (c/(4*a₁)))
    have H' := (le_div_iff₀ (show 0<4*a₁ by positivity)).mp H
    nlinarith
  have hec : (a+a₁)*e≤c/4 := by
    have H : e≤c/(4*(a+a₁)) := (min_le_right (1/(4*a)) _).trans (min_le_left (c/(4*(a+a₁))) _)
    have H' := (le_div_iff₀ (show 0<4*(a+a₁) by positivity)).mp H
    nlinarith
  have hAnear : |A-a|<ε := by
    by_contra! h
    linarith [hgap A ⟨hAlo,hAhi⟩ h,hG,hEm,hT,htc,hec]
  have hvhi : q.2.1<ε := by
    by_contra! h
    have H := mul_le_mul hAlo h hε.le hA.le
    have H' : e≤a₀*ε/(4*(a+a₁)) := (min_le_right (1/(4*a)) _).trans (min_le_right (c/(4*(a+a₁))) (a₀*ε/(4*(a+a₁))))
    have H'' := (le_div_iff₀ (show 0<4*(a+a₁) by positivity)).mp H'
    nlinarith only [hG,hG0,hEm,H,H'',mul_pos ha₀ hε]
  exact ⟨(le_max_right _ _).trans_lt hb,abs_lt.mpr ⟨by linarith [min_le_left ε (min (1/(4*a)) (c/(4*a₁)))],hvhi⟩,hAnear⟩

#print axioms free_competitors_near
#print axioms endpoint_excludes
end Asymptotics.LeftEWPowerRate
