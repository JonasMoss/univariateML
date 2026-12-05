module

public import Asymptotics.Families.TwoPieceStudentBase
public import Asymptotics.Families.BetaPrimeCommon
import all Asymptotics.Families.StudentCommon
import all Asymptotics.Face.StudentTClosure

set_option linter.style.header false

/-! # Joint escape exclusion for the standardized two-piece Student -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TwoPieceStudentRegular

open BetaPrimeCommon (rootRatio)

noncomputable def project (p : V) : S :=
  WithLp.toLp 2 ![chart p 0,log (chart p 1+chart p 2),0]

noncomputable def penalty (x : ℝ) (q : V) (i : Fin 4) :=
  StudentSmallDf.tailPenalty x (sideParam i q)

theorem side_upper (B : ℝ)
    (hB : ∀ x q, q∈Face.StudentT.domain → Face.StudentT.logDensity x q ≤
      B-q 1-StudentSmallDf.tailPenalty x q)
    {q : V} (hq : q∈chartDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    sideLog i x q≤B+log 2-log (q 1+q 2)-penalty x q i := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have h := hB x (sideParam i q) (side_mem hq i)
  change Face.StudentT.logDensity x (sideParam i q)≤B-log (q i)-penalty x q i at h
  unfold sideLog
  rw [log_div (mul_pos two_pos hs).ne' (add_pos hq.1 hq.2.1).ne',log_mul two_ne_zero hs.ne']
  linarith

theorem penalty_total {p : V} (hp : p∈domain) (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    StudentSmallDf.tailPenalty x (project p)≤penalty x (chart p) i := by
  let q := chart p
  have hq := chart_mem hp
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hw : 0<q 1+q 2 := add_pos hq.1 hq.2.1
  have hle : q i≤q 1+q 2 := by rcases hi with rfl|rfl; linarith [hq.2.1]; linarith [hq.1]
  change log (1+((x-q 0)*exp (-log (q 1+q 2)))^2/2)≤
    log (1+((x-q 0)*exp (-log (q i)))^2/2)
  rw [exp_neg,exp_neg,exp_log hw,exp_log hs]
  have h := pow_le_pow_left₀ (inv_nonneg.mpr hw.le) (inv_anti₀ hs hle) 2
  apply log_le_log (by positivity)
  rw [mul_pow,mul_pow]
  linarith [mul_le_mul_of_nonneg_left h (sq_nonneg (x-q 0))]

theorem nuisance_upper (B : ℝ)
    (hB : ∀ x q, q∈Face.StudentT.domain → Face.StudentT.logDensity x q ≤
      B-q 1-StudentSmallDf.tailPenalty x q)
    {p : V} (hp : p∈domain) (x : ℝ) :
    logDensity x p≤B+log 2-(project p) 1-StudentSmallDf.tailPenalty x (project p) := by
  let q := chart p
  have hq := local_subset (chart_mem hp)
  unfold logDensity chartLog
  split
  · have h := side_upper B hB hq 1 (Or.inl rfl) x
    have hh := penalty_total hp 1 (Or.inl rfl) x
    change _≤B+log 2-log (q 1+q 2)-_
    linarith
  · have h := side_upper B hB hq 2 (Or.inr rfl) x
    have hh := penalty_total hp 2 (Or.inr rfl) x
    change _≤B+log 2-log (q 1+q 2)-_
    linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem nuisance_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧ Excludes P (meanGap sample logDensity p)
      (domain \ {q | |(project q) 0|≤M ∧ |(project q) 1|≤H}) 1 := by
  letI := probability hp
  obtain ⟨a,ha,C,hC,hD⟩ := truth_density_envelope hp
  obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
  have hpeak (x : ℝ) : density x p≤C :=
    (hD x).trans (mul_le_of_le_one_right hC.le (rpow_le_one_of_one_le_of_nonpos
      (by linarith [sq_nonneg x]) (by linarith)))
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) (u:=7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (interval_bound hp hpeak) (u:=7/8) (by norm_num)
  exact StudentNuisance.nuisance_exclusion sample logDensity p domain project
    (logDensity_continuous hp).measurable (truth_log_integrable hp)
    (a₀:=1) one_pos (fun x q hq ↦ by simpa using nuisance_upper B hB hq x)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)


theorem tail_mass_positive {p : V} (hp : p ∈ domain) (a : ℝ) :
    0 < (law p).real (Iio a) ∧ 0 < (law p).real (Ioi a) := by
  letI := probability hp
  constructor
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Iio.measure_pos volume ⟨a-1,by simp⟩).ne' ((law_null_iff hp _).mp h)
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Ioi.measure_pos volume ⟨a+1,by simp⟩).ne' ((law_null_iff hp _).mp h)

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
  obtain ⟨B₀,hB⟩ := Face.StudentT.global_logDensity_upper
  let B := B₀+log 2
  let D := min (-1) ((L-B-H-1)/b)
  let A := exp ((D+log (1/2))/2)
  have hA : 0<A := exp_pos _
  let G (n : ℕ) : Set Ω := {w | 0<n} ∩
    {w | L+1 ≤ empiricalMean sample (fun x ↦ logDensity x p) n w} ∩
    {w | b ≤ empiricalMean sample (leftTail M) n w} ∩
    {w | b ≤ empiricalMean sample (rightTail M) n w}
  have mm {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0<n} := by by_cases hn : 0<n <;> simp [hn]
    exact ((h₀.nullMeasurableSet.inter (nullMeasurableSet_le aemeasurable_const (mm (logDensity_continuous hp).measurable n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hlm n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hrm n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae (logDensity_continuous hp).measurable (truth_log_integrable hp),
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
  have hsmall (i : Fin 4) (hi : i=1 ∨ i=2) (hsa : t i<A) (x : ℝ) (hy : 1≤|x-t 0|) :
      sideLog i x t ≤ B+H+D := by
    have hs : 0<t i := by rcases hi with rfl|rfl; exact ht.1; exact ht.2.1
    have hpen := Face.StudentT.tail_penalty_lower (m:=t 0) (η:=log (t i)) one_pos hy
    have he : log (t i)<(D+log (1/2))/2 := by
      rw [← log_exp ((D+log (1/2))/2)]
      exact log_lt_log hs hsa
    have h := side_upper B₀ hB (local_subset ht) i hi x
    change log (1^2/2)-2*log (t i)≤penalty x t i at hpen
    norm_num at hpen
    dsimp [B]
    linarith [h, (abs_le.mp hwid).1]
  have hbase (x : ℝ) : logDensity x q≤B+H := by
    have h := nuisance_upper B₀ hB hq.1 x
    have hn := StudentSmallDf.penalty_nonneg x (project q)
    have hh := (abs_le.mp hq.2.2.1).1
    dsimp [B]
    linarith
  have hpoint (x : ℝ) : logDensity x q≤B+H+
      D*(if t 1<A then leftTail M x else rightTail M x) := by
    by_cases ha : t 1<A
    · rw [if_pos ha]
      by_cases hx : x∈Iio (-M-1)
      · have hx' : x< -M-1 := hx
        have hdist : x-t 0≤ -1 := by linarith [(abs_le.mp hm).1]
        rw [leftTail,indicator_of_mem hx,mul_one]
        change chartLog x t≤_
        rw [chartLog,if_pos (by linarith : x<t 0)]
        exact hsmall 1 (Or.inl rfl) ha x (by rw [abs_of_nonpos (by linarith : x-t 0≤0)]; linarith)
      · rw [leftTail,indicator_of_notMem hx,mul_zero,add_zero]
        exact hbase x
    · rw [if_neg ha]
      have hb' : t 2<A := hq.2.2.2.resolve_left ha
      by_cases hx : x∈Ioi (M+1)
      · have hx' : M+1<x := hx
        have hdist : 1≤x-t 0 := by linarith [(abs_le.mp hm).2]
        rw [rightTail,indicator_of_mem hx,mul_one]
        change chartLog x t≤_
        rw [chartLog,if_neg (by linarith : ¬x<t 0)]
        exact hsmall 2 (Or.inr rfl) hb' x (by rw [abs_of_nonneg (by linarith : 0≤x-t 0)]; linarith)
      · rw [rightTail,indicator_of_notMem hx,mul_zero,add_zero]
        exact hbase x
  let F := fun x : ℝ ↦ if t 1<A then leftTail M x else rightTail M x
  have havg : b≤empiricalMean sample F n w := by
    by_cases ha : t 1<A
    · simpa [F,ha] using hw.1.2
    · simpa [F,ha] using hw.2
  have hmean := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
      (fun i _ ↦ hpoint (sample.obs i w))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
  change empiricalMean sample (fun x ↦ logDensity x q) n w ≤
      empiricalMean sample (fun x ↦ B+H+D*F x) n w at hmean
  have he : empiricalMean sample (fun x ↦ B+H+D*F x) n w =
      B+H+D*empiricalMean sample F n w := by
    unfold empiricalMean
    simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,smul_eq_mul,← Finset.mul_sum]
    field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hn.ne']
  rw [he] at hmean
  have hd := mul_le_mul_of_nonneg_right (min_le_right (-1) ((L-B-H-1)/b)) hb.le
  rw [div_mul_cancel₀ _ hb.ne'] at hd
  change D*b≤L-B-H-1 at hd
  have hh := mul_le_mul_of_nonpos_left havg hD
  unfold meanGap
  change L+1≤empiricalMean sample (fun x ↦ logDensity x p) n w at htruth
  linarith only [htruth,hmean,hd,hh]


theorem side_peak {q : V} (hq : q∈chartDomain) (i : Fin 4)
    (hi : i=1 ∨ i=2) {x : ℝ} (hx : x≠q 0) :
    sideLog i x q<sideLog i (q 0) q := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have hz : 0<((x-q 0)/q i)^2 := sq_pos_of_ne_zero (div_ne_zero (sub_ne_zero.mpr hx) hs.ne')
  rw [sideLog_formula hq i hi,sideLog_formula hq i hi]
  by_cases ht : q 3=0
  · simp only [ht,if_true,sub_self,zero_div,zero_pow (by decide : (2:ℕ)≠0),sub_zero]
    linarith
  · have ht' : 0<q 3 := lt_of_le_of_ne hq.2.2.1 (Ne.symm ht)
    rw [if_neg ht,if_neg ht]
    simp only [sub_self,zero_div,zero_pow (by decide : (2:ℕ)≠0),mul_zero,add_zero,log_one,sub_zero]
    have hlog : 0<log (1+q 3*((x-q 0)/q i)^2) := log_pos (by linarith [mul_pos ht' hz])
    have hc : 0<((q 3)⁻¹+1)/2 := by positivity
    linarith [mul_pos hc hlog]

theorem chart_peak {q : V} (hq : q∈chartDomain) {x : ℝ} (hx : x≠q 0) :
    chartLog x q<chartLog (q 0) q := by
  unfold chartLog
  rw [if_neg (lt_irrefl _)]
  split
  · rw [← sideLog_at_mode hq]
    exact side_peak hq 1 (Or.inl rfl) hx
  · exact side_peak hq 2 (Or.inr rfl) hx

theorem side_obs_deriv {q : V} (hq : q∈chartDomain) (i : Fin 4)
    (hi : i=1 ∨ i=2) (x : ℝ) :
    HasDerivAt (fun y ↦ sideLog i y q) (-(1+q 3)*(x-q 0)/((q i)^2+q 3*(x-q 0)^2)) x := by
  have hs : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
  have h := (Face.StudentT.observationScore_deriv x (side_mem hq i)).add_const
    (log (2*q i/(q 1+q 2)))
  refine h.congr_deriv ?_
  unfold Face.StudentT.observationScore
  change -(1+q 3)*(x-q 0)*exp (-log (q i))^2/
    (1+q 3*((x-q 0)*exp (-log (q i)))^2)=_
  rw [exp_neg,exp_log hs]
  have hD : 0<(q i)^2+q 3*(x-q 0)^2 := by positivity [hq.2.2.1]
  have hE : 0<1+q 3*((x-q 0)*(q i)⁻¹)^2 := by positivity [hq.2.2.1]
  field_simp [hs.ne',hD.ne',hE.ne'] <;> ring

theorem chart_identifiable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain)
    (he : ∀ x,chartLog x p=chartLog x q) : p=q := by
  have hm : p 0=q 0 := by
    by_contra hn
    have h1 := chart_peak hp (Ne.symm hn)
    have h2 := chart_peak hq hn
    rw [he (q 0),he (p 0)] at h1
    linarith only [h1,h2]
  have hEq (i : Fin 4) (hi : i=1 ∨ i=2) (r : ℝ)
      (hr : (i=1 ∧ r<0) ∨ (i=2 ∧ 0<r)) :
      (1+p 3)*((q i)^2+q 3*r^2)=(1+q 3)*((p i)^2+p 3*r^2) := by
    let x := p 0+r
    have hx : x-p 0=r := by dsimp [x]; ring
    have hx' : x-q 0=r := by rw [← hm,hx]
    have hrne : r≠0 := by rcases hr with h|h; exact h.2.ne; exact h.2.ne'
    have h1 := side_obs_deriv hp i hi x
    have h2 := side_obs_deriv hq i hi x
    have hevent : (fun y ↦ sideLog i y p)=ᶠ[𝓝 x] (fun y ↦ sideLog i y q) := by
      rcases hr with ⟨rfl,hr⟩|⟨rfl,hr⟩
      · have hxL : x<p 0 := by dsimp [x]; linarith
        filter_upwards [Iio_mem_nhds hxL] with y hy
        have hh := he y
        unfold chartLog at hh
        rw [if_pos (show y<p 0 from hy),if_pos (by rwa [← hm])] at hh
        exact hh
      · have hxR : p 0<x := by dsimp [x]; linarith
        filter_upwards [Ioi_mem_nhds hxR] with y hy
        have hh := he y
        unfold chartLog at hh
        rw [if_neg (not_lt_of_ge (show p 0<y from hy).le),
          if_neg (not_lt_of_ge (show q 0<y by rwa [← hm]).le)] at hh
        exact hh
    have h := h1.unique (h2.congr_of_eventuallyEq hevent)
    rw [hx,hx'] at h
    have hpi : 0<p i := by rcases hi with rfl|rfl; exact hp.1; exact hp.2.1
    have hqi : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
    have hD : 0<(p i)^2+p 3*r^2 := by positivity [hp.2.2.1]
    have hE : 0<(q i)^2+q 3*r^2 := by positivity [hq.2.2.1]
    have hh := (div_eq_div_iff hD.ne' hE.ne').mp h
    apply mul_right_cancel₀ hrne
    linear_combination -hh
  have h1 := hEq 2 (Or.inr rfl) 1 (Or.inr ⟨rfl,by norm_num⟩)
  have h2 := hEq 2 (Or.inr rfl) 2 (Or.inr ⟨rfl,by norm_num⟩)
  have ht : p 3=q 3 := by linear_combination (h1-h2)/3
  have h3 := hEq 1 (Or.inl rfl) (-1) (Or.inl ⟨rfl,by norm_num⟩)
  rw [ht] at h1 h3
  have hscale (i : Fin 4) (hi : i=1 ∨ i=2) (h : (1+q 3)*((q i)^2+q 3)=
      (1+q 3)*((p i)^2+q 3)) : p i=q i := by
    have hpos : 0<1+q 3 := by linarith [hq.2.2.1]
    have hh := mul_left_cancel₀ hpos.ne' h
    have hpi : 0<p i := by rcases hi with rfl|rfl; exact hp.1; exact hp.2.1
    have hqi : 0<q i := by rcases hi with rfl|rfl; exact hq.1; exact hq.2.1
    nlinarith only [hh,hpi,hqi]
  have ha := hscale 1 (Or.inl rfl) (by simpa using h3)
  have hb := hscale 2 (Or.inr rfl) (by simpa using h1)
  ext i
  fin_cases i <;> assumption

theorem ratio_sq (x : ℝ) {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    (rootRatio chartLog (chart p) q x)^2=chartDensity x q/density x p := by
  unfold rootRatio
  rw [← exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [show (2:ℝ)*((chartLog x q-chartLog x (chart p))/2)=
    chartLog x q-chartLog x (chart p) by ring,exp_sub]
  rfl

theorem ratio_sq_integrable {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    Integrable (fun x ↦ (rootRatio chartLog (chart p) q x)^2) (law p) := by
  rw [integrable_law_iff hp]
  apply (Integrable.of_integral_ne_zero ((chart_integral hq).trans_ne one_ne_zero)).congr
  filter_upwards [] with x
  rw [ratio_sq x hp hq]
  field_simp [(density_pos x p).ne']

theorem ratio_sq_mean {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    (∫ x,(rootRatio chartLog (chart p) q x)^2 ∂law p)=1 := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (density_pos _ p).le,smul_eq_mul,ratio_sq _ hp hq]
  have he (x : ℝ) : density x p*(chartDensity x q/density x p)=chartDensity x q := by
    field_simp [(density_pos x p).ne']
  simp_rw [he]
  exact chart_integral hq

theorem ratio_measurable {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    Measurable (rootRatio chartLog (chart p) q) :=
  (((chartLog_continuous hq).sub (chartLog_continuous (local_subset (chart_mem hp)))).div_const 2).rexp.measurable

theorem ratio_integrable {p q : V} (hp : p∈domain) (hq : q∈chartDomain) :
    Integrable (rootRatio chartLog (chart p) q) (law p) := by
  letI := probability hp
  apply ((integrable_const 1).add (ratio_sq_integrable hp hq)).mono' (ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio chartLog (chart p) q x‖≤1+(rootRatio chartLog (chart p) q x)^2
  rw [Real.norm_of_nonneg (show 0≤rootRatio chartLog (chart p) q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio chartLog (chart p) q x-1)]

theorem ratio_strict {p q : V} (hp : p∈domain) (hq : q∈chartDomain) (hne : q≠chart p) :
    (∫ x,rootRatio chartLog (chart p) q x ∂law p)<1 := by
  letI := probability hp
  apply BetaPrimeCommon.rootRatio_integral_lt_one (ratio_integrable hp hq)
    (ratio_sq_integrable hp hq) (ratio_sq_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc := (chartLog_continuous hq).ae_eq_iff_eq (μ:=volume) (chartLog_continuous (local_subset (chart_mem hp)))
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  apply chart_identifiable hq (local_subset (chart_mem hp))
  intro x
  exact congrFun hEq x


set_option maxHeartbeats 800000 in
theorem compact_chart_excludes {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {K A : Set V} (hK : IsCompact K) (hA : IsCompact A) (hAK : A⊆K)
    (hKD : K⊆chartDomain) (hpA : chart p∉A) :
    ∃ δ>0, Excludes P (meanGap sample chartLog (chart p)) A δ := by
  letI := probability hp
  obtain ⟨C,hC,hD⟩ := compact_chart_density hK hKD
  let g (x : ℝ) := C*(1+x^2)^(-1:ℝ)
  have hgi : Integrable g := by
    simpa [g,StudentSmallDf.weight] using (StudentSmallDf.weighted_kernel_integrable
      (a:=1) (b:=0) (by norm_num)).const_mul C
  have hratio : Integrable (fun x ↦ g x/density x p) (law p) := by
    rw [integrable_law_iff hp]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(density_pos x p).ne']
  let R (x : ℝ) (q : V) := rootRatio chartLog (chart p) q x
  have htruth (x : ℝ) : R x (chart p)=1 := by simp [R,rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (ratio_measurable hp (local_subset (chart_mem hp))) (ratio_integrable hp (local_subset (chart_mem hp)))
    (fun q hq ↦ ratio_measurable hp (hKD hq)) (fun q hq ↦ ratio_integrable hp (hKD hq))
    (fun x ↦ (((chartLog_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/density x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (density_pos x p).le
      rw [← ratio_sq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio chartLog (chart p) u x-1)])
    (fun q hq hn ↦ by
      have h := ratio_strict hp (hKD hq) hn
      change (∫ x,R x q ∂law p)<∫ x,R x (chart p) ∂law p
      simp only [htruth,integral_const,probReal_univ,one_smul]
      exact h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (chartLog (sample.obs i w) q-chartLog (sample.obs i w) (chart p))
      ≤ ∑ i ∈ Finset.range n, 2*(R (sample.obs i w) q-R (sample.obs i w) (chart p)) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((chartLog (sample.obs i w) q-chartLog (sample.obs i w) (chart p))/2)
      unfold R rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0≤(n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]


theorem excludes_outside_ball {p : V} (hp : p∈domain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample logDensity p) (domain \ Metric.ball p r) δ := by
  obtain ⟨M,H,hM,hH,hE⟩ := nuisance_excludes hp sample
  obtain ⟨a,ha,hS⟩ := side_exclusion hp sample M H
  let K : Set V := {q | |q 0|≤M ∧ a≤q 1 ∧ q 1≤exp H ∧ a≤q 2 ∧ q 2≤exp H ∧
    0≤q 3 ∧ q 3≤1/2}
  have hKD : K⊆chartDomain := fun q hq ↦ ⟨ha.trans_le hq.2.1,ha.trans_le hq.2.2.2.1,hq.2.2.2.2.2⟩
  have hclosed : IsClosed K := by
    exact (isClosed_le ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).abs) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)).inter
      ((isClosed_le (PiLp.continuous_apply 2 _ 1) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)).inter
      ((isClosed_le (PiLp.continuous_apply 2 _ 2) continuous_const).inter
      ((isClosed_le continuous_const (PiLp.continuous_apply 2 _ 3)).inter
      (isClosed_le (PiLp.continuous_apply 2 _ 3) continuous_const))))))
  have hK : IsCompact K := by
    apply (isCompact_closedBall (0:V) (M+2*exp H+1)).of_isClosed_subset hclosed
    intro q hq
    rw [Metric.mem_closedBall,dist_zero_right]
    have h0 := pow_le_pow_left₀ (abs_nonneg _) hq.1 2
    have h1 := pow_le_pow_left₀ (hKD hq).1.le hq.2.2.1 2
    have h2 := pow_le_pow_left₀ (hKD hq).2.1.le hq.2.2.2.2.1 2
    have h3 := pow_le_pow_left₀ (hKD hq).2.2.1 (hKD hq).2.2.2 2
    rw [sq_abs] at h0
    have hr' : 0≤M+2*exp H+1 := by positivity
    apply (sq_le_sq₀ (norm_nonneg _) hr').mp
    rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_four]
    nlinarith only [h0,h1,h2,h3,mul_nonneg hM (exp_pos H).le,hM,exp_pos H,sq_nonneg (exp H)]
  have hpC := chart_mem hp
  have hc := (report_smooth.continuousOn (chart p) hpC).continuousAt (localDomain_open.mem_nhds hpC)
  obtain ⟨s,hs,hsball⟩ := Metric.mem_nhds_iff.mp
    (hc (Metric.ball_mem_nhds (report (chart p)) hr))
  let A := K ∩ {q | s≤dist q (chart p)}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : chart p∉A := by
    intro h
    have hh : s≤dist (chart p) (chart p) := h.2
    simpa [not_le.mpr hs] using hh
  obtain ⟨δ,hδ,hW⟩ := compact_chart_excludes hp sample hK hA inter_subset_left hKD hpA
  obtain ⟨G,hG,hW⟩ := hW
  have hcompact : Excludes P (meanGap sample logDensity p) {q ∈ domain | chart q∈A} δ := by
    refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
    exact hW n w hw (chart q) hq.2
  refine ⟨min (min 1 1) δ,lt_min (lt_min one_pos one_pos) hδ,((hE.union hS).union hcompact).mono ?_ le_rfl⟩
  intro q hq
  by_cases hN : |(project q) 0|≤M ∧ |(project q) 1|≤H
  · by_cases hs' : chart q 1<a ∨ chart q 2<a
    · exact Or.inl (Or.inr ⟨hq.1,hN.1,hN.2,hs'⟩)
    · right
      refine ⟨hq.1,?_,?_⟩
      · have ht := chart_mem hq.1
        have hwidth : chart q 1+chart q 2≤exp H := by
          have h := exp_le_exp.mpr (abs_le.mp hN.2).2
          change exp (log (chart q 1+chart q 2))≤exp H at h
          rwa [exp_log (add_pos ht.1 ht.2.1)] at h
        exact ⟨hN.1,not_lt.mp (fun h ↦ hs' (Or.inl h)),by linarith [ht.2.1],
          not_lt.mp (fun h ↦ hs' (Or.inr h)),by linarith [ht.1],ht.2.2.1.le,ht.2.2.2.le⟩
      · by_contra! hlt
        have hh := hsball (show chart q∈Metric.ball (chart p) s from Metric.mem_ball.mpr (lt_of_not_ge hlt))
        have hphys : report (chart q)∈Metric.ball (report (chart p)) r := hh
        rw [report_chart hq.1,report_chart hp] at hphys
        exact hq.2 hphys
  · exact Or.inl (Or.inl ⟨hq.1,hN⟩)

end Asymptotics.TwoPieceStudentRegular
