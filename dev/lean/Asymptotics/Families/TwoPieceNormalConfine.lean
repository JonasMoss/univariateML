module

public import Asymptotics.Families.TwoPieceNormalBase
public import Asymptotics.Families.HuberLocal
import all Asymptotics.Families.StudentCommon

set_option linter.style.header false

/-! # Uniform two-piece normal confinement, including both half-normal faces -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceNormalRegular

open UnivariateML.TwoPieceNormal (halfMean)
open BetaPrimeCommon (rootRatio)

theorem natural_peak {p : V} (hp : p∈domain) {x : ℝ} (hx : x≠p 0) :
    naturalLog x p<naturalLog (p 0) p := by
  rw [naturalLog_eq,naturalLog_eq]
  simp only [sub_self,zero_pow (by decide : (2:ℕ)≠0),zero_div,sub_zero]
  have hs : 0<(if x<p 0 then p 1 else p 2) := by split; exact hp.1; exact hp.2
  exact sub_lt_self _ (div_pos (sq_pos_of_ne_zero (sub_ne_zero.mpr hx)) (by positivity))

theorem natural_identifiable {p q : V} (hp : p∈domain) (hq : q∈domain)
    (he : ∀ x,naturalLog x p=naturalLog x q) : p=q := by
  have hm : p 0=q 0 := by
    by_contra hn
    have h1 := natural_peak hp (Ne.symm hn)
    have h2 := natural_peak hq hn
    rw [he (q 0),he (p 0)] at h1
    linarith only [h1,h2]
  have hpk := he (p 0)
  simp only [naturalLog_eq,hm,sub_self,zero_pow (by decide : (2:ℕ)≠0),zero_div,sub_zero] at hpk
  have hL := he (p 0-1)
  have hR := he (p 0+1)
  rw [naturalLog_eq,naturalLog_eq,if_pos (by linarith : p 0-1<p 0),hm,
    if_pos (by linarith : q 0-1<q 0)] at hL
  rw [naturalLog_eq,naturalLog_eq,if_neg (by linarith : ¬p 0+1<p 0),hm,
    if_neg (by linarith : ¬q 0+1<q 0)] at hR
  have h1 : p 1=q 1 := by
    have h : (2*(p 1)^2)⁻¹=(2*(q 1)^2)⁻¹ := by
      have hL' : naturalLog (q 0) p=naturalLog (q 0) q := he _
      have hle : (q 0-1-q 0)^2=1 := by ring
      rw [hle,one_div,one_div] at hL
      linarith only [hL,hpk]
    have hh := inv_injective h
    nlinarith only [hh,hp.1,hq.1,sq_nonneg (p 1-q 1),mul_self_nonneg (p 1-q 1)]
  have h2 : p 2=q 2 := by
    have h : (2*(p 2)^2)⁻¹=(2*(q 2)^2)⁻¹ := by
      have hle : (q 0+1-q 0)^2=1 := by ring
      rw [hle,one_div,one_div] at hR
      linarith only [hR,hpk]
    have hh := inv_injective h
    nlinarith only [hh,hp.2,hq.2,sq_nonneg (p 2-q 2),mul_self_nonneg (p 2-q 2)]
  ext i
  fin_cases i <;> assumption

theorem identifiable {p q : V} (hp : p∈domain) (hq : q∈domain)
    (he : ∀ x,logDensity x p=logDensity x q) : p=q := by
  have h := natural_identifiable (chart_mem hp) (chart_mem hq) he
  rw [← report_chart hp,← report_chart hq,h]

theorem naturalLog_continuousOn (x : ℝ) : ContinuousOn (naturalLog x) domain := by
  have h (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have ha : Continuous (fun p : V ↦ leftPart x p) := ((h 0).sub continuous_const).max continuous_const
  have hb : Continuous (fun p : V ↦ rightPart x p) := (continuous_const.sub (h 0)).max continuous_const
  have hs : ContinuousOn (fun p : V ↦ log (halfMean/(p 1+p 2))) domain :=
    (continuousOn_const.div (((h 1).add (h 2)).continuousOn (s:=domain))
      (fun p hp ↦ (add_pos hp.1 hp.2).ne')).log (fun p hp ↦ (div_pos half_pos (add_pos hp.1 hp.2)).ne')
  have hL : ContinuousOn (fun p : V ↦ (leftPart x p)^2/(2*(p 1)^2)) domain :=
    (ha.pow 2).continuousOn.div ((continuous_const.mul ((h 1).pow 2)).continuousOn (s:=domain))
      (fun p hp ↦ by positivity [hp.1])
  have hR : ContinuousOn (fun p : V ↦ (rightPart x p)^2/(2*(p 2)^2)) domain :=
    (hb.pow 2).continuousOn.div ((continuous_const.mul ((h 2).pow 2)).continuousOn (s:=domain))
      (fun p hp ↦ by positivity [hp.2])
  exact (hs.sub hL).sub hR

theorem logDensity_continuousOn (x : ℝ) : ContinuousOn (logDensity x) domain :=
  (naturalLog_continuousOn x).comp chart_smooth.continuousOn (fun _ h ↦ chart_mem h)

theorem ratio_sq (x : ℝ) {p q : V} (hp : p∈domain) (hq : q∈domain) :
    (rootRatio logDensity p q x)^2=density x q/density x p := by
  unfold rootRatio
  rw [← exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [show (2:ℝ)*((logDensity x q-logDensity x p)/2)=
    logDensity x q-logDensity x p by ring,exp_sub]
  rfl

theorem ratio_sq_integrable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun x ↦ (rootRatio logDensity p q x)^2) (law p) := by
  rw [integrable_law_iff]
  apply (Integrable.of_integral_ne_zero ((density_integral hq).trans_ne one_ne_zero)).congr
  filter_upwards [] with x
  rw [ratio_sq x hp hq]
  field_simp [(density_pos x p).ne']

theorem ratio_sq_mean {p q : V} (hp : p∈domain) (hq : q∈domain) :
    (∫ x,(rootRatio logDensity p q x)^2 ∂law p)=1 := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous p).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul,ratio_sq _ hp hq]
  have he (x : ℝ) : density x p*(density x q/density x p)=density x q := by
    field_simp [(density_pos x p).ne']
  simp_rw [he]
  exact density_integral hq

theorem ratio_measurable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Measurable (rootRatio logDensity p q) :=
  (((logDensity_continuous q).sub (logDensity_continuous p)).div_const 2).rexp.measurable

theorem ratio_integrable {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (rootRatio logDensity p q) (law p) := by
  letI := probability hp
  apply ((integrable_const 1).add (ratio_sq_integrable hp hq)).mono' (ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio logDensity p q x‖≤1+(rootRatio logDensity p q x)^2
  rw [Real.norm_of_nonneg (show 0≤rootRatio logDensity p q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio logDensity p q x-1)]

theorem ratio_strict {p q : V} (hp : p∈domain) (hq : q∈domain) (hne : q≠p) :
    (∫ x,rootRatio logDensity p q x ∂law p)<1 := by
  letI := probability hp
  apply BetaPrimeCommon.rootRatio_integral_lt_one (ratio_integrable hp hq)
    (ratio_sq_integrable hp hq) (ratio_sq_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff p A).mp hA
  have hc := (logDensity_continuous q).ae_eq_iff_eq (μ:=volume) (logDensity_continuous p)
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  apply identifiable hq hp
  intro x
  exact congrFun hEq x

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

set_option maxHeartbeats 800000 in
theorem compact_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {K A : Set V} (hK : IsCompact K) (hA : IsCompact A) (hAK : A⊆K)
    (hKD : K⊆domain) (hpA : p∉A) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) A δ := by
  letI := probability hp
  obtain ⟨C,a,hC,ha,hD⟩ := compact_density_envelope hK hKD
  let g (x : ℝ) := C*exp (-a*|x|)
  have hgi : Integrable g := by simpa [g] using (Asymptotics.Burr.integrable_abs_pow_exp 0 ha).const_mul C
  have hratio : Integrable (fun x ↦ g x/density x p) (law p) := by
    rw [integrable_law_iff]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(density_pos x p).ne']
  let R (x : ℝ) (q : V) := rootRatio logDensity p q x
  have htruth (x : ℝ) : R x p=1 := by simp [R,rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (ratio_measurable hp hp) (ratio_integrable hp hp)
    (fun q hq ↦ ratio_measurable hp (hKD hq)) (fun q hq ↦ ratio_integrable hp (hKD hq))
    (fun x ↦ (((logDensity_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/density x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (density_pos x p).le
      rw [← ratio_sq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio logDensity p u x-1)])
    (fun q hq hn ↦ by
      have h := ratio_strict hp (hKD hq) hn
      change (∫ x,R x q ∂law p)<∫ x,R x p ∂law p
      simp only [htruth,integral_const,probReal_univ,one_smul]
      exact h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (logDensity (sample.obs i w) q-logDensity (sample.obs i w) p)
      ≤ ∑ i ∈ Finset.range n, 2*(R (sample.obs i w) q-R (sample.obs i w) p) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((logDensity (sample.obs i w) q-logDensity (sample.obs i w) p)/2)
      unfold R rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0≤(n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]

theorem nuisance_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧ Excludes P (meanGap sample logDensity p)
      (domain \ {q | |(project q) 0|≤M ∧ |(project q) 1|≤H}) 1 := by
  letI := probability hp
  obtain ⟨C,a,hC,ha,hD⟩ := density_exp_upper hp
  have hpeak (x : ℝ) : density x p≤C :=
    (hD x).trans (mul_le_of_le_one_right hC.le (exp_le_one_iff.mpr (by nlinarith [mul_nonneg ha.le (abs_nonneg x)])))
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) (u:=7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (interval_bound hp hpeak) (u:=7/8) (by norm_num)
  exact StudentNuisance.nuisance_exclusion sample logDensity p domain project
    (logDensity_continuous p).measurable (truth_log_integrable hp)
    (a₀:=1) one_pos (fun x q hq ↦ by simpa using nuisance_upper hq x)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)


theorem tail_mass_positive {p : V} (hp : p ∈ domain) (a : ℝ) :
    0 < (law p).real (Iio a) ∧ 0 < (law p).real (Ioi a) := by
  letI := probability hp
  constructor
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Iio.measure_pos volume ⟨a-1,by simp⟩).ne' ((law_null_iff p _).mp h)
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Ioi.measure_pos volume ⟨a+1,by simp⟩).ne' ((law_null_iff p _).mp h)

noncomputable def leftTail (M x : ℝ) := (Iio (-M-1)).indicator (fun _ ↦ (1:ℝ)) x
noncomputable def rightTail (M x : ℝ) := (Ioi (M+1)).indicator (fun _ ↦ (1:ℝ)) x

theorem side_exclusion {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    (M H : ℝ) :
    ∃ A>0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | |(project q) 0|≤M ∧ |(project q) 1|≤H ∧
        (chart q 1<A ∨ chart q 2<A)} 1 := by
  letI := probability hp
  let L := (∫ x, logDensity x p ∂law p)-2
  let l := ∫ x,leftTail M x ∂law p
  let r := ∫ x,rightTail M x ∂law p
  have hlm : Measurable (leftTail M) := measurable_const.indicator measurableSet_Iio
  have hrm : Measurable (rightTail M) := measurable_const.indicator measurableSet_Ioi
  have hli : Integrable (leftTail M) (law p) := (integrable_const _).indicator measurableSet_Iio
  have hri : Integrable (rightTail M) (law p) := (integrable_const _).indicator measurableSet_Ioi
  have hl : 0 < l := by
    unfold l leftTail
    rw [integral_indicator measurableSet_Iio,integral_const]
    simp only [smul_eq_mul,mul_one,Measure.real,Measure.restrict_apply_univ]
    exact (tail_mass_positive hp (-M-1)).1
  have hr : 0 < r := by
    unfold r rightTail
    rw [integral_indicator measurableSet_Ioi,integral_const]
    simp only [smul_eq_mul,mul_one,Measure.real,Measure.restrict_apply_univ]
    exact (tail_mass_positive hp (M+1)).2
  let b := min l r/2
  have hb : 0 < b := _root_.half_pos (lt_min hl hr)
  let D := min (-1) ((L-log halfMean-H-1)/b)
  let A := sqrt (1/(2*(1+|D|)))
  have hA : 0<A := sqrt_pos.2 (by positivity)
  let G (n : ℕ) : Set Ω := {w | 0<n} ∩
    {w | L+1 ≤ empiricalMean sample (fun x ↦ logDensity x p) n w} ∩
    {w | b ≤ empiricalMean sample (leftTail M) n w} ∩
    {w | b ≤ empiricalMean sample (rightTail M) n w}
  have mm {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0<n} := by by_cases hn : 0<n <;> simp [hn]
    exact ((h₀.nullMeasurableSet.inter (nullMeasurableSet_le aemeasurable_const (mm (logDensity_continuous p).measurable n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hlm n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hrm n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae (logDensity_continuous p).measurable (truth_log_integrable hp),
      sample.empiricalMean_tendsto_ae hlm hli,sample.empiricalMean_tendsto_ae hrm hri]
      with w ht hl' hr'
    have hL : L+1 < ∫ x,logDensity x p ∂law p := by dsimp [L]; linarith
    have hbl : b < l := by dsimp [b]; linarith [min_le_left l r]
    have hbr : b < r := by dsimp [b]; linarith [min_le_right l r]
    filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually_const_lt hL,
      hl'.eventually_const_lt hbl,hr'.eventually_const_lt hbr] with n hn ht' hl'' hr''
    exact ⟨⟨⟨hn,ht'.le⟩,hl''.le⟩,hr''.le⟩
  refine ⟨A,hA,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw q hq
  have hn := hw.1.1.1
  have htruth := hw.1.1.2
  let t := chart q
  have ht := chart_mem hq.1
  have hm : |t 0|≤M := hq.2.1
  have hwid : |log (t 1+t 2)|≤H := hq.2.2.1
  have hD : D≤0 := (min_le_left _ _).trans (by norm_num)
  have hsmall (s : ℝ) (hs : 0<s) (hsa : s<A) (y : ℝ) (hy : 1≤|y|) :
      -(y^2/(2*s^2))≤D := by
    have hs2 := pow_le_pow_left₀ hs.le hsa.le 2
    have hA2 : A^2=1/(2*(1+|D|)) := sq_sqrt (by positivity)
    rw [hA2] at hs2
    have hd := (le_div_iff₀ (show 0<2*(1+|D|) by positivity)).mp hs2
    have hY := pow_le_pow_left₀ (by norm_num : (0:ℝ)≤1) hy 2
    rw [sq_abs,one_pow] at hY
    apply neg_le.mp
    apply (le_div_iff₀ (mul_pos (by norm_num) (sq_pos_of_pos hs))).2
    have hAbs := neg_le_abs D
    have hh := mul_le_mul_of_nonneg_right hAbs (show 0≤2*s^2 by positivity)
    nlinarith only [hd,hY,hh,sq_nonneg s]
  have hpoint (x : ℝ) : logDensity x q≤log halfMean+H+
      D*(if t 1<A then leftTail M x else rightTail M x) := by
    change naturalLog x t≤_
    rw [naturalLog_eq,log_div half_pos.ne' (add_pos ht.1 ht.2).ne']
    have hbase := (abs_le.mp hwid).1
    have hnon : 0≤(x-t 0)^2/(2*(if x<t 0 then t 1 else t 2)^2) := by positivity
    by_cases ha : t 1<A
    · rw [if_pos ha]
      by_cases hx : x∈Iio (-M-1)
      · have hx' : x< -M-1 := hx
        have hdist : x-t 0≤ -1 := by linarith [(abs_le.mp hm).1]
        rw [leftTail,indicator_of_mem hx,mul_one,if_pos (by linarith : x<t 0)]
        have hh := hsmall (t 1) ht.1 ha (x-t 0) (by rw [abs_of_nonpos (by linarith : x-t 0≤0)]; linarith)
        linarith
      · rw [leftTail,indicator_of_notMem hx,mul_zero,add_zero]
        linarith
    · rw [if_neg ha]
      have hb' : t 2<A := hq.2.2.2.resolve_left ha
      by_cases hx : x∈Ioi (M+1)
      · have hx' : M+1<x := hx
        have hdist : 1≤x-t 0 := by linarith [(abs_le.mp hm).2]
        rw [rightTail,indicator_of_mem hx,mul_one,if_neg (by linarith : ¬x<t 0)]
        have hh := hsmall (t 2) ht.2 hb' (x-t 0) (by rw [abs_of_nonneg (by linarith : 0≤x-t 0)]; linarith)
        linarith
      · rw [rightTail,indicator_of_notMem hx,mul_zero,add_zero]
        linarith
  let F := fun x : ℝ ↦ if t 1<A then leftTail M x else rightTail M x
  have havg : b≤empiricalMean sample F n w := by
    by_cases ha : t 1<A
    · simpa [F,ha] using hw.1.2
    · simpa [F,ha] using hw.2
  have hmean := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
      (fun i _ ↦ hpoint (sample.obs i w))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
  change empiricalMean sample (fun x ↦ logDensity x q) n w ≤
      empiricalMean sample (fun x ↦ log halfMean+H+D*F x) n w at hmean
  have he : empiricalMean sample (fun x ↦ log halfMean+H+D*F x) n w =
      log halfMean+H+D*empiricalMean sample F n w := by
    unfold empiricalMean
    simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,smul_eq_mul,← Finset.mul_sum]
    field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hn.ne']
  rw [he] at hmean
  have hd := mul_le_mul_of_nonneg_right (min_le_right (-1) ((L-log halfMean-H-1)/b)) hb.le
  rw [div_mul_cancel₀ _ hb.ne'] at hd
  change D*b≤L-log halfMean-H-1 at hd
  have hh := mul_le_mul_of_nonpos_left havg hD
  unfold meanGap
  change L+1≤empiricalMean sample (fun x ↦ logDensity x p) n w at htruth
  linarith only [htruth,hmean,hd,hh]

theorem excludes_outside_ball {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) (domain \ Metric.ball p r) δ := by
  obtain ⟨M,H,hM,hH,hE⟩ := nuisance_excludes hp sample
  obtain ⟨a,ha,hS⟩ := side_exclusion hp sample M H
  let S : Set V := {q | |q 0|≤M ∧ a≤q 1 ∧ q 1≤exp H ∧ a≤q 2 ∧ q 2≤exp H}
  have hSD : S⊆domain := fun q hq ↦ ⟨ha.trans_le hq.2.1,ha.trans_le hq.2.2.2.1⟩
  have hclosed : IsClosed S := by
    exact (isClosed_le ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).abs) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      (isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const))))
  have hScompact : IsCompact S := by
    apply (isCompact_closedBall (0:V) (M+2*exp H)).of_isClosed_subset hclosed
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    have hn := HuberRegular.norm_le_sum q
    rw [Fin.sum_univ_three] at hn
    change ‖q‖≤|q 0|+|q 1|+|q 2| at hn
    rw [abs_of_pos (hSD hq).1,abs_of_pos (hSD hq).2] at hn
    linarith only [hn,hq.1,hq.2.2.1,hq.2.2.2.2]
  let K := report '' S
  have hK : IsCompact K := hScompact.image_of_continuousOn (report_smooth.continuousOn.mono hSD)
  have hKD : K⊆domain := by rintro _ ⟨q,hq,rfl⟩; exact report_mem (hSD hq)
  let A := K ∩ {q | r≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p∉A := by intro h; have hh := h.2; change r≤dist p p at hh; simpa [not_le.mpr hr] using hh
  obtain ⟨δ,hδ,hW⟩ := compact_excludes hp sample hK hA inter_subset_left hKD hpA
  refine ⟨min (min 1 1) δ,lt_min (lt_min one_pos one_pos) hδ,((hE.union hS).union hW).mono ?_ le_rfl⟩
  intro q hq
  by_cases hN : |(project q) 0|≤M ∧ |(project q) 1|≤H
  · by_cases hs : chart q 1<a ∨ chart q 2<a
    · exact Or.inl (Or.inr ⟨hq.1,hN.1,hN.2,hs⟩)
    · right
      constructor
      · have ht := chart_mem hq.1
        have hwidth : chart q 1+chart q 2≤exp H := by
          have h := exp_le_exp.mpr (abs_le.mp hN.2).2
          change exp (log (chart q 1+chart q 2))≤exp H at h
          rwa [exp_log (add_pos ht.1 ht.2)] at h
        have hmem : chart q∈S := ⟨hN.1,not_lt.mp (fun h ↦ hs (Or.inl h)),
          by linarith [ht.2],not_lt.mp (fun h ↦ hs (Or.inr h)),by linarith [ht.1]⟩
        exact ⟨chart q,hmem,report_chart hq.1⟩
      · exact not_lt.mp (fun h ↦ hq.2 (Metric.mem_ball.mpr h))
  · exact Or.inl (Or.inl ⟨hq.1,hN⟩)

end Asymptotics.TwoPieceNormalRegular
