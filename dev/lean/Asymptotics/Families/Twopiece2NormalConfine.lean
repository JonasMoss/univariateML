module
public import Asymptotics.Families.SkewStudentNormalInformation
public import Asymptotics.Families.SkewNormalInteriorConfine
import all UnivariateML.Family.StudentSkew
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal ContDiff
namespace Asymptotics.Twopiece2NormalConfine
open SkewStudentCDF
open Singular.SkewNormal (directDomain directLogDensity)
open BetaPrimeCommon (rootRatio)
abbrev N := SkewNormalInterior.V

noncomputable def truth (p : N) : Chart :=
  (WithLp.toLp 2 ![p 0,log (p 1),0],p 2)

theorem truth_mem (T : ℝ) (hT : 0≤T) (p : N) : truth p∈chartDomain T := by
  exact ⟨le_rfl,hT⟩

theorem truth_density {p : N} (hp : p∈directDomain) (x : ℝ) :
    chartDensity x (truth p)=Singular.SkewNormal.density x p := by
  rw [chartDensity_normal x (show (truth p).1 2=0 from rfl)]
  congr 1
  ext i
  fin_cases i <;> simp [truth,exp_log (show 0<p 1 from hp)]

theorem seam_identifiable {p : N} (hp : p∈directDomain) {q : Chart} {T : ℝ}
    (hq : q∈chartDomain T) (he : ∀ x,chartDensity x q=chartDensity x (truth p)) :
    q=truth p := by
  by_cases hz : q.1 2=0
  · let r : N := WithLp.toLp 2 ![q.1 0,exp (q.1 1),q.2]
    have hr : r∈directDomain := exp_pos _
    have hEq : ∀ x,directLogDensity x r=directLogDensity x p := by
      intro x
      unfold directLogDensity
      rw [← chartDensity_normal x hz,he,truth_density hp]
    have h := SkewNormalInterior.identifiable hr hp hEq
    apply Prod.ext
    · ext i
      fin_cases i
      · change q.1 0=p 0
        have hm : r 0=p 0 := congrArg (fun v : N => v 0) h
        exact hm
      · have hs := congrArg (fun v : N => v 1) h
        change exp (q.1 1)=p 1 at hs
        change q.1 1=log (p 1)
        rw [← hs,log_exp]
      · exact hz
    · have hm : r 2=p 2 := congrArg (fun v : N => v 2) h
      exact hm
  · have ht : 0<q.1 2 := lt_of_le_of_ne hq.1 (Ne.symm hz)
    have hr := report_interior ht
    apply False.elim (normal_face_distinct hr (q:=truth p) rfl ?_)
    intro x
    rw [← chartDensity_eq x hr,chart_report ht,he]

theorem chart_ratio_sq (x : ℝ) {p : N} (hp : p ∈ directDomain) {q : Chart} (hq : q ∈ (chartDomain T)) :
    (rootRatio chartLog (truth p) q x)^2 = chartDensity x q/Singular.SkewNormal.density x p := by
  unfold rootRatio
  rw [← exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [show (2:ℝ)*((chartLog x q-chartLog x (truth p))/2)=
    chartLog x q-chartLog x (truth p) by ring,exp_sub]
  rw [chartLog,chartLog,exp_log (chartDensity_pos x hq),truth_density hp,
    exp_log (Singular.SkewNormal.density_pos x hp)]

theorem chart_ratio_sq_integrable {p : N} (hp : p ∈ directDomain) {q : Chart} (hq : q ∈ (chartDomain T)) :
    Integrable (fun x ↦ (rootRatio chartLog (truth p) q x)^2) (SkewNormalInterior.law p) := by
  rw [SkewNormalInterior.integrable_law_iff hp]
  apply (Integrable.of_integral_ne_zero ((chartDensity_integral hq).trans_ne one_ne_zero)).congr
  filter_upwards [] with x
  rw [chart_ratio_sq x hp hq]
  field_simp [(Singular.SkewNormal.density_pos x hp).ne']

theorem chart_ratio_sq_mean {p : N} (hp : p ∈ directDomain) {q : Chart} (hq : q ∈ (chartDomain T)) :
    (∫ x,(rootRatio chartLog (truth p) q x)^2 ∂SkewNormalInterior.law p)=1 := by
  rw [SkewNormalInterior.law,integral_withDensity_eq_integral_toReal_smul (SkewNormalInterior.density_measurable p).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (Singular.SkewNormal.density_pos _ hp).le,smul_eq_mul]
  simp_rw [chart_ratio_sq _ hp hq]
  have he (x : ℝ) : Singular.SkewNormal.density x p*(chartDensity x q/Singular.SkewNormal.density x p)=chartDensity x q := by
    field_simp [(Singular.SkewNormal.density_pos x hp).ne']
  simp_rw [he]
  exact chartDensity_integral hq

theorem chart_ratio_measurable {p : N} (hp : p ∈ directDomain) {q : Chart} (hq : q ∈ (chartDomain T)) :
    Measurable (rootRatio chartLog (truth p) q) :=
  (((chartLog_continuous hq).sub (chartLog_continuous (truth_mem T (hq.1.trans hq.2) p))).div_const 2).rexp.measurable

theorem chart_ratio_integrable {p : N} (hp : p ∈ directDomain) {q : Chart} (hq : q ∈ (chartDomain T)) :
    Integrable (rootRatio chartLog (truth p) q) (SkewNormalInterior.law p) := by
  let := SkewNormalInterior.probability hp
  apply ((integrable_const 1).add (chart_ratio_sq_integrable hp hq)).mono'
    (chart_ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio chartLog (truth p) q x‖≤1+(rootRatio chartLog (truth p) q x)^2
  rw [Real.norm_of_nonneg (show 0≤rootRatio chartLog (truth p) q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio chartLog (truth p) q x-1)]

theorem chart_ratio_strict {p : N} (hp : p ∈ directDomain) {q : Chart} (hq : q ∈ (chartDomain T))
    (hne : q≠truth p) : (∫ x,rootRatio chartLog (truth p) q x ∂SkewNormalInterior.law p)<1 := by
  let := SkewNormalInterior.probability hp
  apply BetaPrimeCommon.rootRatio_integral_lt_one (chart_ratio_integrable hp hq)
    (chart_ratio_sq_integrable hp hq) (chart_ratio_sq_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ SkewNormalInterior.law p := fun A hA ↦ (SkewNormalInterior.law_null_iff hp A).mp hA
  have hc := (chartLog_continuous hq).ae_eq_iff_eq (μ := volume) (chartLog_continuous (truth_mem T (hq.1.trans hq.2) p))
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  apply seam_identifiable hp hq
  intro x
  exact log_injOn_pos (chartDensity_pos x hq) (chartDensity_pos x (truth_mem T (hq.1.trans hq.2) p)) (congrFun hEq x)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_chart_excludes (hT : 1≤T) {p : N} (hp : p ∈ directDomain) (sample : IIDSample P (SkewNormalInterior.law p))
    {K A : Set Chart} (hK : IsCompact K) (hA : IsCompact A) (hAK : A⊆K)
    (hKD : K⊆(chartDomain T)) (hpA : truth p∉A) :
    ∃ δ>0, Excludes P (meanGap sample chartLog (truth p)) A δ := by
  let := SkewNormalInterior.probability hp
  obtain ⟨C,hC,hD⟩ := chart_density_envelope hT hK hKD
  let a := (T⁻¹+1)/2
  have ha : 1/2<a := by dsimp [a]; linarith [inv_pos.mpr (show 0<T by linarith)]
  let g (x : ℝ) := C*(1+x^2)^(-a)
  have hgi : Integrable g := by
    simpa [g,StudentSmallDf.weight,rpow_zero] using
      (StudentSmallDf.weighted_kernel_integrable (a := a) (b := 0) (by linarith)).const_mul C
  have hratio : Integrable (fun x ↦ g x/Singular.SkewNormal.density x p) (SkewNormalInterior.law p) := by
    rw [SkewNormalInterior.integrable_law_iff hp]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(Singular.SkewNormal.density_pos x hp).ne']
  let R (x : ℝ) (q : Chart) := rootRatio chartLog (truth p) q x
  have htruth (x : ℝ) : R x (truth p)=1 := by simp [R,rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (chart_ratio_measurable hp (truth_mem T (by linarith [hT]) p)) (chart_ratio_integrable hp (truth_mem T (by linarith [hT]) p))
    (fun q hq ↦ chart_ratio_measurable hp (hKD hq)) (fun q hq ↦ chart_ratio_integrable hp (hKD hq))
    (fun x ↦ (((chartLog_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/Singular.SkewNormal.density x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (Singular.SkewNormal.density_pos x hp).le
      rw [← chart_ratio_sq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio chartLog (truth p) u x-1)])
    (fun q hq hn ↦ by
      have h := chart_ratio_strict hp (hKD hq) hn
      change (∫ x,R x q ∂SkewNormalInterior.law p)<∫ x,R x (truth p) ∂SkewNormalInterior.law p
      simp only [htruth,integral_const,probReal_univ,one_smul]
      exact h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (chartLog (sample.obs i w) q-chartLog (sample.obs i w) (truth p))
      ≤ ∑ i ∈ Finset.range n, 2*(R (sample.obs i w) q-R (sample.obs i w) (truth p)) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((chartLog (sample.obs i w) q-chartLog (sample.obs i w) (truth p))/2)
      unfold R rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0 ≤ (n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]



/-- Use the inverse-df chart directly for the nuisance exclusion,
including its zero-shape face. -/
theorem nuisance_excludes {T : ℝ} (hT : 1≤T) {p : N} (hp : p∈directDomain)
    (sample : IIDSample P (SkewNormalInterior.law p)) :
    ∃ M H : ℝ, 0≤M ∧ 0≤H ∧ Excludes P (meanGap sample chartLog (truth p))
      (chartDomain T \ {q | |q.1 0|≤M ∧ |q.1 1|≤H}) 1 := by
  let := SkewNormalInterior.probability hp
  have ht : truth p∈chartDomain T := truth_mem T (by linarith) p
  obtain ⟨B,hB⟩ := StudentSmallDf.logDensity_upper hT
  have hup (x : ℝ) (q : Chart) (hq : q∈chartDomain T) :
      chartLog x q ≤ B+log 2-q.1 1-((T⁻¹+1)/2)*StudentSmallDf.tailPenalty x q.1 := by
    have hd := chartDensity_upper x hq
    have hh := log_le_log (chartDensity_pos x hq) hd
    rw [StudentCommon.density,log_mul two_ne_zero (exp_pos _).ne',log_exp] at hh
    exact le_trans hh (by linarith [hB x q.1 hq])
  obtain ⟨C,c,hC,hc,hD⟩ := SkewNormalInterior.compact_density_envelope
    (K:={p}) isCompact_singleton (singleton_subset_iff.mpr hp)
  have hpeak (x : ℝ) : Singular.SkewNormal.density x p≤C :=
    (hD x p (mem_singleton _)).trans (mul_le_of_le_one_right hC.le
      (exp_le_one_iff.mpr (by nlinarith [mul_nonneg hc.le (sq_nonneg x)])))
  have hinterval (m d : ℝ) (hd : 0<d) :
      (SkewNormalInterior.law p (Icc (m-2*d) (m+2*d))).toReal ≤ C*(4*d) := by
    let S : Set ℝ := Icc (m-2*d) (m+2*d)
    have hm : MeasurableSet S := measurableSet_Icc
    haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
    have hi := (SkewNormalInterior.density_integrable hp).restrict (s := S)
    have hn : 0 ≤ᵐ[volume.restrict S] fun x ↦ Singular.SkewNormal.density x p :=
      ae_of_all _ fun x ↦ (Singular.SkewNormal.density_pos x hp).le
    change (SkewNormalInterior.law p S).toReal ≤ _
    rw [SkewNormalInterior.law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
      ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
    calc
      _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hpeak
      _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp
  let a₀ := (T⁻¹+1)/2
  have ha : 1/2<a₀ := by dsimp [a₀]; linarith [inv_pos.mpr (show 0<T by linarith)]
  let b := (1+(2*a₀)⁻¹)/2
  have hb : 0<b := by dsimp [b]; positivity
  have hb1 : b<1 := by
    dsimp [b]
    linarith [inv_lt_one_of_one_lt₀ (show 1<2*a₀ by linarith)]
  let e := (1-b)/2
  have he : 0<e := by dsimp [e]; linarith
  have hbe : b+e<1 := by dsimp [e]; linarith
  have hc' : 1/2<a₀*b := by
    have hh : a₀*b=a₀/2+1/4 := by dsimp [b]; field_simp [show a₀≠0 by linarith]; ring
    linarith
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν := SkewNormalInterior.law p) hbe
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC hinterval hbe
  have hI : Integrable (fun x ↦ chartLog x (truth p)) (SkewNormalInterior.law p) := by
    apply (SkewNormalInterior.log_integrable hp hp).congr
    filter_upwards [] with x
    rw [chartLog,truth_density hp,directLogDensity]
  exact StudentNuisance.nuisance_exclusion sample chartLog (truth p) (chartDomain T) Prod.fst
    (chartLog_continuous ht).measurable hI (a₀:=a₀) (by linarith) hup hb he hc' hM hd hbulk haway


theorem cdfInv_uniform_small {ε : ℝ} (he : 0<ε) :
    ∃ R>0, ∀ t≥(0:ℝ), ∀ z≤-R, cdfInv t z<ε := by
  obtain ⟨R,hR,hstudent⟩ := cdf_uniform_small he
  obtain ⟨S,hS⟩ := eventually_atBot.mp
    (UnivariateML.SkewLSGaussian.cdf_atBot.eventually (Iio_mem_nhds he))
  refine ⟨max R (|S|+1),by positivity,?_⟩
  intro t ht z hz
  by_cases h : t=0
  · rw [cdfInv,ite_eq_left h]
    exact hS z (by linarith [le_max_right R (|S|+1),neg_abs_le S])
  · rw [cdfInv,ite_eq_right h]
    exact hstudent _ (by linarith [inv_nonneg.mpr ht]) z (by linarith [le_max_left R (|S|+1)])

theorem arg_lower {t : ℝ} (ht : 0≤t) (z : ℝ) :
    min 1 |z| ≤ |z| *sqrt ((1+t)/(1+t*z^2)) := by
  have hD : 0<1+t*z^2 := by positivity
  have hN : 0≤(1+t)/(1+t*z^2) := by positivity
  apply (sq_le_sq₀ (le_min zero_le_one (abs_nonneg _)) (by positivity)).mp
  rw [mul_pow,sq_abs,sq_sqrt hN]
  by_cases hz : |z|≤1
  · rw [min_eq_right hz,sq_abs]
    have hz2 : z^2≤1 := by simpa using pow_le_pow_left₀ (abs_nonneg z) hz 2
    have h : 1≤(1+t)/(1+t*z^2) := (le_div_iff₀ hD).mpr (by nlinarith [mul_nonneg ht (sub_nonneg.mpr hz2)])
    exact le_mul_of_one_le_right (sq_nonneg z) h
  · rw [min_eq_left (le_of_not_ge hz),one_pow,← mul_div_assoc]
    have hz2 : 1≤z^2 := by simpa using pow_le_pow_left₀ zero_le_one (le_of_not_ge hz) 2
    apply (le_div_iff₀ hD).mpr
    nlinarith

theorem slant_exclusion {T : ℝ} (hT : 1≤T) {p : N} (hp : p∈directDomain) (sample : IIDSample P (SkewNormalInterior.law p))
    {M H : ℝ} (hM : 0 ≤ M) (hH : 0 ≤ H) :
    ∃ A > (0:ℝ), Excludes P (meanGap sample chartLog (truth p))
      {q ∈ chartDomain T | |q.1 0| ≤ M ∧ |q.1 1| ≤ H ∧ A < |q.2|} 1 := by
  let := SkewNormalInterior.probability hp
  have htruth_eq (x : ℝ) : chartLog x (truth p)=directLogDensity x p := by
    rw [chartLog,truth_density hp,directLogDensity]
  have hI : Integrable (fun x ↦ chartLog x (truth p)) (SkewNormalInterior.law p) := by
    simpa only [htruth_eq] using SkewNormalInterior.log_integrable hp hp
  have hmtruth := (chartLog_continuous (truth_mem T (by linarith) p)).measurable
  obtain ⟨B,hB⟩ := StudentSmallDf.logDensity_upper hT
  let L := (∫ x, chartLog x (truth p) ∂SkewNormalInterior.law p)-2
  let l := ∫ x,leftTail M x ∂SkewNormalInterior.law p
  let r := ∫ x,rightTail M x ∂SkewNormalInterior.law p
  have hlm : Measurable (leftTail M) := measurable_const.indicator measurableSet_Iio
  have hrm : Measurable (rightTail M) := measurable_const.indicator measurableSet_Ioi
  have hli : Integrable (leftTail M) (SkewNormalInterior.law p) := (integrable_const _).indicator measurableSet_Iio
  have hri : Integrable (rightTail M) (SkewNormalInterior.law p) := (integrable_const _).indicator measurableSet_Ioi
  have hl : 0 < l := by
    unfold l leftTail
    rw [integral_indicator measurableSet_Iio,integral_const]
    simp only [smul_eq_mul,mul_one,Measure.real,Measure.restrict_apply_univ]
    exact (SkewNormalInterior.tail_mass_positive hp (-M-1)).1
  have hr : 0 < r := by
    unfold r rightTail
    rw [integral_indicator measurableSet_Ioi,integral_const]
    simp only [smul_eq_mul,mul_one,Measure.real,Measure.restrict_apply_univ]
    exact (SkewNormalInterior.tail_mass_positive hp (M+1)).2
  let b := min l r/2
  have hb : 0 < b := half_pos (lt_min hl hr)
  let k := min 1 (exp (-H))
  have hk : 0 < k := lt_min one_pos (exp_pos _)
  let D := min (-1) ((L-B-H-log 2-1)/b)
  obtain ⟨R,hR,hsmall⟩ := cdfInv_uniform_small (exp_pos D)
  let A := R/k
  have hA : 0 < A := div_pos hR hk
  let G (n : ℕ) : Set Ω := {w | 0<n} ∩
    {w | L+1 ≤ empiricalMean sample (fun x ↦ chartLog x (truth p)) n w} ∩
    {w | b ≤ empiricalMean sample (leftTail M) n w} ∩
    {w | b ≤ empiricalMean sample (rightTail M) n w}
  have mm {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0<n} := by by_cases hn : 0<n <;> simp [hn]
    exact ((h₀.nullMeasurableSet.inter (nullMeasurableSet_le aemeasurable_const (mm hmtruth n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hlm n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hrm n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae hmtruth hI,
      sample.empiricalMean_tendsto_ae hlm hli,sample.empiricalMean_tendsto_ae hrm hri]
      with w ht hl' hr'
    have hL : L+1 < ∫ x,chartLog x (truth p) ∂SkewNormalInterior.law p := by dsimp [L]; linarith
    have hbl : b < l := by dsimp [b]; linarith [min_le_left l r]
    have hbr : b < r := by dsimp [b]; linarith [min_le_right l r]
    filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually_const_lt hL,
      hl'.eventually_const_lt hbl,hr'.eventually_const_lt hbr] with n hn ht' hl'' hr''
    exact ⟨⟨⟨hn,ht'.le⟩,hl''.le⟩,hr''.le⟩
  refine ⟨A,hA,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw q hq
  have hn := hw.1.1.1
  have htruth := hw.1.1.2
  have hdom := hq.1
  have ht : 0≤q.1 2 := hdom.1
  have hscale' : exp (-H) ≤ exp (-(q.1 1)) :=
    exp_le_exp.mpr (by linarith [(abs_le.mp hq.2.2.1).2])
  have hR' : R < |q.2| * k := (div_lt_iff₀ hk).mp hq.2.2.2
  let f (x : ℝ) := log (cdfInv (q.1 2) (chartArg x q))
  have hneg (x : ℝ) : f x ≤ 0 := log_nonpos (cdfInv_pos ht _).le (cdfInv_le_one ht _)
  have hpoint (x : ℝ) : f x ≤ D*(if 0 ≤ q.2 then leftTail M x else rightTail M x) := by
    let y := StudentCommon.residual x q.1
    have hbad (hy : exp (-H) ≤ |y|) (hsign : q.2*y ≤ 0) : f x ≤ D := by
      have hlow := arg_lower ht y
      have hk' : k ≤ min 1 |y| := min_le_min le_rfl hy
      have hargabs : R < |chartArg x q| := by
        unfold chartArg
        rw [abs_mul,abs_mul,abs_of_nonneg (sqrt_nonneg _),mul_assoc]
        exact hR'.trans_le (mul_le_mul_of_nonneg_left (hk'.trans hlow) (abs_nonneg _))
      have hargneg : chartArg x q ≤ 0 := mul_nonpos_of_nonpos_of_nonneg hsign (sqrt_nonneg _)
      rw [abs_of_nonpos hargneg] at hargabs
      have hh := hsmall (q.1 2) ht (chartArg x q) (by linarith)
      change log (cdfInv (q.1 2) (chartArg x q)) ≤ D
      rw [← log_exp D]
      exact log_le_log (cdfInv_pos ht _) hh.le
    by_cases hsign : 0 ≤ q.2
    · rw [ite_eq_left hsign]
      by_cases hx : x ∈ Iio (-M-1)
      · have hx' : x < -M-1 := hx
        have hdist : x-q.1 0 ≤ -1 := by linarith [(abs_le.mp hq.2.1).1]
        have hy : y ≤ -exp (-(q.1 1)) := by
          dsimp [y,StudentCommon.residual]
          simpa [div_eq_mul_inv] using mul_le_mul_of_nonneg_right hdist (exp_pos (-(q.1 1))).le
        have hyle : y ≤ 0 := hy.trans (neg_nonpos.mpr (exp_pos (-(q.1 1))).le)
        rw [leftTail,indicator_of_mem hx,mul_one]
        exact hbad (by rw [abs_of_nonpos hyle]; linarith) (mul_nonpos_of_nonneg_of_nonpos hsign hyle)
      · rw [leftTail,indicator_of_notMem hx,mul_zero]
        exact hneg x
    · rw [ite_eq_right hsign]
      by_cases hx : x ∈ Ioi (M+1)
      · have hx' : M+1 < x := hx
        have hdist : 1 ≤ x-q.1 0 := by linarith [(abs_le.mp hq.2.1).2]
        have hy : exp (-(q.1 1)) ≤ y := by
          dsimp [y,StudentCommon.residual]
          simpa [div_eq_mul_inv] using mul_le_mul_of_nonneg_right hdist (exp_pos (-(q.1 1))).le
        have hyle : 0 ≤ y := (exp_pos (-(q.1 1))).le.trans hy
        rw [rightTail,indicator_of_mem hx,mul_one]
        exact hbad (by rw [abs_of_nonneg hyle]; linarith) (mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge hsign) hyle)
      · rw [rightTail,indicator_of_notMem hx,mul_zero]
        exact hneg x
  have hD : D ≤ 0 := (min_le_left _ _).trans (by norm_num)
  have havg : empiricalMean sample f n w ≤ D*b := by
    have h := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
      (fun i _ ↦ hpoint (sample.obs i w))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
    change empiricalMean sample f n w ≤
      empiricalMean sample (fun x ↦ D*(if 0 ≤ q.2 then leftTail M x else rightTail M x)) n w at h
    have he : empiricalMean sample (fun x ↦ D*(if 0 ≤ q.2 then leftTail M x else rightTail M x)) n w =
      D*empiricalMean sample (fun x ↦ if 0 ≤ q.2 then leftTail M x else rightTail M x) n w := by
      simp [empiricalMean,smul_eq_mul,← Finset.mul_sum]; ring
    rw [he] at h
    by_cases hsign : 0 ≤ q.2
    · simp only [hsign,ite_true] at h
      exact h.trans (mul_le_mul_of_nonpos_left hw.1.2 hD)
    · simp only [hsign,ite_false] at h
      exact h.trans (mul_le_mul_of_nonpos_left hw.2 hD)
  have hup (x : ℝ) : chartLog x q ≤ B+H+log 2+f x := by
    unfold chartLog chartDensity
    rw [StudentCommon.density,log_mul (exp_pos _).ne' (mul_pos two_pos (cdfInv_pos ht _)).ne',
      log_exp,log_mul two_ne_zero (cdfInv_pos ht _).ne']
    have h := hB x q.1 hdom
    have hnon := StudentSmallDf.penalty_nonneg x q.1
    have hscale := (abs_le.mp hq.2.2.1).1
    have hh : 0≤((T⁻¹+1)/2)*StudentSmallDf.tailPenalty x q.1 :=
      mul_nonneg (by positivity [show 0<T by linarith]) hnon
    dsimp [f]
    linarith
  have hmean := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
    (fun i _ ↦ hup (sample.obs i w))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
  change empiricalMean sample (fun x ↦ chartLog x q) n w ≤
    empiricalMean sample (fun x ↦ B+H+log 2+f x) n w at hmean
  have he : empiricalMean sample (fun x ↦ B+H+log 2+f x) n w =
      B+H+log 2+empiricalMean sample f n w := by
    unfold empiricalMean
    simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,smul_eq_mul]
    field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hn.ne']
  rw [he] at hmean
  have hd := mul_le_mul_of_nonneg_right (min_le_right (-1) ((L-B-H-log 2-1)/b)) hb.le
  rw [div_mul_cancel₀ _ hb.ne'] at hd
  change D*b ≤ L-B-H-log 2-1 at hd
  unfold meanGap
  change L+1 ≤ empiricalMean sample (fun x ↦ chartLog x (truth p)) n w at htruth
  linarith



/-- All finite inverse-df boxes, including the normal seam, confine
uniformly to any chart neighborhood of the normal truth. -/
theorem excludes_outside_ball (T : ℝ) (hT : 1≤T) {p : N} (hp : p∈directDomain)
    (sample : IIDSample P (SkewNormalInterior.law p)) {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample chartLog (truth p))
      (chartDomain T \ Metric.ball (truth p) r) δ := by
  obtain ⟨M,H,hM,hH,hE⟩ := nuisance_excludes hT hp sample
  obtain ⟨A,hA,hslant⟩ := slant_exclusion hT hp sample hM hH
  let R := sqrt (M^2+H^2+T^2)
  let K : Set Chart :=
    (StudentSmallDf.closedDomain T ∩ Metric.closedBall (0:StudentCommon.V) R) ×ˢ Icc (-A) A
  have hK : IsCompact K :=
    ((isCompact_closedBall _ _).inter_left (StudentSmallDf.closedDomain_closed T)).prod isCompact_Icc
  have hKD : K⊆chartDomain T := fun q hq ↦ hq.1.1
  let S := K ∩ {q | r≤dist q (truth p)}
  have hS : IsCompact S := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpS : truth p∉S := by
    intro h
    have hh : r≤dist (truth p) (truth p) := h.2
    simpa [not_le.mpr hr] using hh
  obtain ⟨δ,hδ,hsep⟩ := compact_chart_excludes hT hp sample hK hS inter_subset_left hKD hpS
  refine ⟨min (min 1 1) δ,lt_min (lt_min one_pos one_pos) hδ,
    ((hE.union hslant).union hsep).mono ?_ le_rfl⟩
  intro q hq
  by_cases h : |q.1 0|≤M ∧ |q.1 1|≤H
  · by_cases ht : |q.2|≤A
    · apply Or.inr
      have hnorm : ‖q.1‖≤R := by
        apply (Real.le_sqrt (norm_nonneg _) (by positivity)).mpr
        rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_three]
        have h0 := pow_le_pow_left₀ (abs_nonneg _) h.1 2
        have h1 := pow_le_pow_left₀ (abs_nonneg _) h.2 2
        have h2 := pow_le_pow_left₀ hq.1.1 hq.1.2 2
        simp only [sq_abs] at h0 h1
        linarith
      exact ⟨⟨⟨hq.1,by simpa [Metric.mem_closedBall,dist_zero_right] using hnorm⟩,
        abs_le.mp ht⟩,by simpa [Metric.mem_ball,not_lt] using hq.2⟩
    · exact Or.inl (Or.inr ⟨hq.1,h.1,h.2,lt_of_not_ge ht⟩)
  · exact Or.inl (Or.inl ⟨hq.1,h⟩)


/-- Consistency of any sequence of competitive fits in the closed
bounded reciprocal-df chart. The comparison is merely to truth and
therefore includes closure maximizers and vanishing mean-likelihood slack. -/
theorem competitive_consistent (T : ℝ) (hT : 1≤T) {p : N} (hp : p∈directDomain)
    (sample : IIDSample P (SkewNormalInterior.law p)) (m : EstimatorSequence Ω Chart)
    (slack : ℕ→Ω→ℝ) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w∈chartDomain T ∧
      meanGap sample chartLog (truth p) n w (m.estimate n w)≤slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate (truth p) := by
  apply consistent_of_positive_excludes (C:=meanGap sample chartLog (truth p)) (domain:=chartDomain T) (K:=chartDomain T) m
  · refine ⟨1,one_pos,?_⟩
    refine ⟨fun _ ↦ univ,by simp,?_⟩
    simp
  · intro ε hε
    obtain ⟨δ,hδ,hE⟩ := excludes_outside_ball T hT hp sample hε
    refine ⟨δ,hδ,hE.mono ?_ le_rfl⟩
    intro q hq
    exact ⟨hq.1,by simpa [Metric.mem_ball,not_lt] using hq.2⟩
  · exact hs
  · exact hfit

end Asymptotics.Twopiece2NormalConfine
