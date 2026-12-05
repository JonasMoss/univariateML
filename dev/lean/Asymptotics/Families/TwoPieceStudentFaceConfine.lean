module

public import Asymptotics.Families.TwoPieceStudentConfine
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

/-! # Compact separation at the closed two-piece Student chart -/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.TwoPieceStudentFace

open TwoPieceStudentRegular
open BetaPrimeCommon (rootRatio)

noncomputable def law (p : V) : Measure ℝ :=
  volume.withDensity (fun x ↦ ENNReal.ofReal (chartDensity x p))

theorem density_continuous {p : V} (hp : p∈chartDomain) :
    Continuous (fun x ↦ chartDensity x p) := (chartLog_continuous hp).rexp

theorem density_integrable {p : V} (hp : p∈chartDomain) :
    Integrable (fun x ↦ chartDensity x p) :=
  Integrable.of_integral_ne_zero ((chart_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p∈chartDomain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (chartDensity_pos x p).le),chart_integral hp,ENNReal.ofReal_one]

theorem law_null_iff {p : V} (hp : p∈chartDomain) (S : Set ℝ) : law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_continuous hp).measurable.ennreal_ofReal]
  have he : {x | ENNReal.ofReal (chartDensity x p)≠0}=univ := by
    ext x
    simp [chartDensity_pos x p]
  rw [he,univ_inter]

theorem integrable_law_iff {p : V} (hp : p∈chartDomain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ chartDensity x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (chartDensity_pos _ p).le,smul_eq_mul]


/-- A tail bound integrable to power 3/4 suffices for the entropy
of the chart truth, including the two shape endpoints. -/
theorem truth_log_integrable {p : V} (hp : p∈chartDomain) :
    Integrable (fun x ↦ chartLog x p) (law p) := by
  obtain ⟨C,hC,hD⟩ := compact_chart_density (K:={p}) isCompact_singleton
    (singleton_subset_iff.mpr hp)
  have hd (x : ℝ) : chartDensity x p≤C*(1+x^2)^(-1:ℝ) := hD x p (mem_singleton p)
  have hpeak (x : ℝ) : chartDensity x p≤C :=
    (hd x).trans (mul_le_of_le_one_right hC.le
      (rpow_le_one_of_one_le_of_nonpos (by linarith [sq_nonneg x]) (by norm_num)))
  have hi : Integrable (fun x : ℝ ↦ C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ))) := by
    simpa [StudentSmallDf.weight] using (StudentSmallDf.weighted_kernel_integrable (a:=3/4) (b:=0) (by norm_num)).const_mul (C^(3/4:ℝ))
  have he (x : ℝ) : chartDensity x p^(3/4:ℝ) ≤ C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ)) := by
    have hh := rpow_le_rpow (chartDensity_pos x p).le (hd x) (by norm_num : (0:ℝ)≤3/4)
    rw [mul_rpow hC.le (by positivity),← rpow_mul (by positivity : 0≤1+x^2)] at hh
    norm_num at hh
    exact hh
  have hb (x : ℝ) : chartDensity x p * |chartLog x p| ≤
      (|log C|+1)*chartDensity x p+4*(C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ))) := by
    let d := chartDensity x p
    have hpos : 0<d := chartDensity_pos x p
    have hlog : log d=chartLog x p := log_exp _
    rw [← hlog]
    change d*|log d|≤_
    by_cases h : 1≤d
    · rw [abs_of_nonneg (log_nonneg h)]
      have hl := log_le_log hpos (hpeak x)
      have h1 := mul_le_mul_of_nonneg_left (hl.trans (le_abs_self _)) hpos.le
      change d*log d≤(|log C|+1)*d+_
      linarith [h1, show 0≤C^(3/4:ℝ)*(1+x^2)^(-(3/4:ℝ)) by positivity]
    · have h' : d<1 := lt_of_not_ge h
      rw [abs_of_nonpos (log_nonpos hpos.le h'.le),← log_inv]
      have hi := log_le_rpow_div (inv_nonneg.mpr hpos.le)
        (show (0:ℝ)<1/4 by norm_num)
      have hh := mul_le_mul_of_nonneg_left hi hpos.le
      have hpow : d*(d⁻¹^(1/4:ℝ)/(1/4))=4*d^(3/4:ℝ) := by
        rw [inv_rpow hpos.le,← rpow_neg hpos.le]
        calc
          _ = 4*(d^ (1:ℝ)*d^ (-(1/4):ℝ)) := by rw [rpow_one]; ring
          _ = _ := by rw [← rpow_add hpos]; norm_num
      rw [hpow] at hh
      exact hh.trans (by linarith [he x, show 0≤(|log C|+1)*d by positivity])
  rw [integrable_law_iff hp]
  apply (((density_integrable hp).const_mul (|log C|+1)).add (hi.const_mul 4)).mono'
    ((density_continuous hp).mul (chartLog_continuous hp)).aestronglyMeasurable
  filter_upwards [] with x
  change ‖chartDensity x p * chartLog x p‖ ≤ _
  rw [norm_mul,Real.norm_of_nonneg (chartDensity_pos x p).le,Real.norm_eq_abs]
  exact hb x

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem ratio_sq (x : ℝ) {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    (rootRatio chartLog (p) q x)^2=chartDensity x q/chartDensity x p := by
  unfold rootRatio
  rw [← exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [show (2:ℝ)*((chartLog x q-chartLog x (p))/2)=
    chartLog x q-chartLog x (p) by ring,exp_sub]
  rfl

theorem ratio_sq_integrable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    Integrable (fun x ↦ (rootRatio chartLog (p) q x)^2) (law p) := by
  rw [integrable_law_iff hp]
  apply (Integrable.of_integral_ne_zero ((chart_integral hq).trans_ne one_ne_zero)).congr
  filter_upwards [] with x
  rw [ratio_sq x hp hq]
  field_simp [(chartDensity_pos x p).ne']

theorem ratio_sq_mean {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    (∫ x,(rootRatio chartLog (p) q x)^2 ∂law p)=1 := by
  rw [law,integral_withDensity_eq_integral_toReal_smul (density_continuous hp).measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (chartDensity_pos _ p).le,smul_eq_mul,ratio_sq _ hp hq]
  have he (x : ℝ) : chartDensity x p*(chartDensity x q/chartDensity x p)=chartDensity x q := by
    field_simp [(chartDensity_pos x p).ne']
  simp_rw [he]
  exact chart_integral hq

theorem ratio_measurable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    Measurable (rootRatio chartLog (p) q) :=
  (((chartLog_continuous hq).sub (chartLog_continuous (hp))).div_const 2).rexp.measurable

theorem ratio_integrable {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) :
    Integrable (rootRatio chartLog (p) q) (law p) := by
  letI := probability hp
  apply ((integrable_const 1).add (ratio_sq_integrable hp hq)).mono' (ratio_measurable hp hq).aestronglyMeasurable
  filter_upwards [] with x
  change ‖rootRatio chartLog (p) q x‖≤1+(rootRatio chartLog (p) q x)^2
  rw [Real.norm_of_nonneg (show 0≤rootRatio chartLog (p) q x from (exp_pos _).le)]
  nlinarith [sq_nonneg (rootRatio chartLog (p) q x-1)]

theorem ratio_strict {p q : V} (hp : p∈chartDomain) (hq : q∈chartDomain) (hne : q≠p) :
    (∫ x,rootRatio chartLog (p) q x ∂law p)<1 := by
  letI := probability hp
  apply BetaPrimeCommon.rootRatio_integral_lt_one (ratio_integrable hp hq)
    (ratio_sq_integrable hp hq) (ratio_sq_mean hp hq)
  intro he
  have hac : (volume : Measure ℝ) ≪ law p := fun A hA ↦ (law_null_iff hp A).mp hA
  have hc := (chartLog_continuous hq).ae_eq_iff_eq (μ:=volume) (chartLog_continuous (hp))
  have hEq := hc.mp (hac.ae_eq he)
  apply hne
  apply chart_identifiable hq (hp)
  intro x
  exact congrFun hEq x


set_option maxHeartbeats 800000 in
theorem compact_chart_excludes {p : V} (hp : p∈chartDomain) (sample : IIDSample P (law p))
    {K A : Set V} (hK : IsCompact K) (hA : IsCompact A) (hAK : A⊆K)
    (hKD : K⊆chartDomain) (hpA : p∉A) :
    ∃ δ>0, Excludes P (meanGap sample chartLog (p)) A δ := by
  letI := probability hp
  obtain ⟨C,hC,hD⟩ := compact_chart_density hK hKD
  let g (x : ℝ) := C*(1+x^2)^(-1:ℝ)
  have hgi : Integrable g := by
    simpa [g,StudentSmallDf.weight] using (StudentSmallDf.weighted_kernel_integrable
      (a:=1) (b:=0) (by norm_num)).const_mul C
  have hratio : Integrable (fun x ↦ g x/chartDensity x p) (law p) := by
    rw [integrable_law_iff hp]
    apply hgi.congr
    filter_upwards [] with x
    field_simp [(chartDensity_pos x p).ne']
  let R (x : ℝ) (q : V) := rootRatio chartLog (p) q x
  have htruth (x : ℝ) : R x (p)=1 := by simp [R,rootRatio]
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous sample hA hAK hpA
    (ratio_measurable hp (hp)) (ratio_integrable hp (hp))
    (fun q hq ↦ ratio_measurable hp (hKD hq)) (fun q hq ↦ ratio_integrable hp (hKD hq))
    (fun x ↦ (((chartLog_continuousOn x).sub continuousOn_const).div_const 2).rexp.mono hKD)
    (by
      intro q hq
      refine ⟨univ,fun x ↦ 1+g x/chartDensity x p,isOpen_univ,mem_univ q,
        (integrable_const 1).add hratio,?_⟩
      filter_upwards [] with x
      intro u hu
      have hh := div_le_div_of_nonneg_right (hD x u hu.1) (chartDensity_pos x p).le
      rw [← ratio_sq x hp (hKD hu.1)] at hh
      nlinarith [sq_nonneg (rootRatio chartLog (p) u x-1)])
    (fun q hq hn ↦ by
      have h := ratio_strict hp (hKD hq) hn
      change (∫ x,R x q ∂law p)<∫ x,R x (p) ∂law p
      simp only [htruth,integral_const,probReal_univ,one_smul]
      exact h)
  refine ⟨2*δ,by positivity,?_⟩
  obtain ⟨G,hG,hE⟩ := hE
  refine ⟨G,hG,fun n w hw q hq ↦ ?_⟩
  have h := hE n w hw q hq
  have hs : ∑ i ∈ Finset.range n, (chartLog (sample.obs i w) q-chartLog (sample.obs i w) (p))
      ≤ ∑ i ∈ Finset.range n, 2*(R (sample.obs i w) q-R (sample.obs i w) (p)) :=
    Finset.sum_le_sum fun i _ ↦ by
      have hh := add_one_le_exp ((chartLog (sample.obs i w) q-chartLog (sample.obs i w) (p))/2)
      unfold R rootRatio
      rw [sub_self,zero_div,exp_zero]
      linarith
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_sub_distrib] at hs
  have hb := mul_le_mul_of_nonneg_left hs (by positivity : 0≤(n:ℝ)⁻¹)
  unfold meanGap empiricalMean at h ⊢
  simp only [smul_eq_mul] at h ⊢
  nlinarith only [hb,h]



theorem interval_bound {p : V} (hp : p∈chartDomain) {C : ℝ}
    (hC : ∀ x,chartDensity x p≤C) (m d : ℝ) (hd : 0<d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal≤C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable hp).restrict (s := S)
  have hn : 0≤ᵐ[volume.restrict S] fun x ↦ chartDensity x p := ae_of_all _ fun x ↦ (chartDensity_pos x p).le
  change (law p S).toReal≤_
  rw [law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp



noncomputable def project (p : V) : S :=
  WithLp.toLp 2 ![p 0,log (p 1+p 2),0]

theorem penalty_total {p : V} (hp : p∈chartDomain) (i : Fin 4) (hi : i=1 ∨ i=2) (x : ℝ) :
    StudentSmallDf.tailPenalty x (project p)≤penalty x (p) i := by
  let q := p
  have hq := hp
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
    {p : V} (hp : p∈chartDomain) (x : ℝ) :
    chartLog x p≤B+log 2-(project p) 1-StudentSmallDf.tailPenalty x (project p) := by
  let q := p
  have hq := hp
  unfold chartLog
  split
  · have h := side_upper B hB hq 1 (Or.inl rfl) x
    have hh := penalty_total hp 1 (Or.inl rfl) x
    change _≤B+log 2-log (q 1+q 2)-_
    linarith
  · have h := side_upper B hB hq 2 (Or.inr rfl) x
    have hh := penalty_total hp 2 (Or.inr rfl) x
    change _≤B+log 2-log (q 1+q 2)-_
    linarith


theorem nuisance_excludes {p : V} (hp : p∈chartDomain) (sample : IIDSample P (law p)) :
    ∃ M H : ℝ,0≤M ∧ 0≤H ∧ Excludes P (meanGap sample chartLog p)
      (chartDomain \ {q | |(project q) 0|≤M ∧ |(project q) 1|≤H}) 1 := by
  letI := probability hp
  obtain ⟨C,hC,hD⟩ := compact_chart_density (K:={p}) isCompact_singleton (singleton_subset_iff.mpr hp)
  obtain ⟨B,hB⟩ := Face.StudentT.global_logDensity_upper
  have hpeak (x : ℝ) : chartDensity x p≤C :=
    (hD x p (mem_singleton p)).trans (mul_le_of_le_one_right hC.le (rpow_le_one_of_one_le_of_nonpos
      (by linarith [sq_nonneg x]) (by norm_num)))
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν:=law p) (u:=7/8) (by norm_num)
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean hC
    (interval_bound hp hpeak) (u:=7/8) (by norm_num)
  exact StudentNuisance.nuisance_exclusion sample chartLog p chartDomain project
    (chartLog_continuous hp).measurable (truth_log_integrable hp)
    (a₀:=1) one_pos (fun x q hq ↦ by simpa using nuisance_upper B hB hq x)
    (b:=3/4) (e:=1/8) (by norm_num) (by norm_num) (by norm_num)
    hM hd (by norm_num at hbulk ⊢; exact hbulk)
    (fun m ↦ by norm_num at haway ⊢; exact haway m)


theorem tail_mass_positive {p : V} (hp : p ∈ chartDomain) (a : ℝ) :
    0 < (law p).real (Iio a) ∧ 0 < (law p).real (Ioi a) := by
  letI := probability hp
  constructor
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Iio.measure_pos volume ⟨a-1,by simp⟩).ne' ((law_null_iff hp _).mp h)
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Ioi.measure_pos volume ⟨a+1,by simp⟩).ne' ((law_null_iff hp _).mp h)


theorem side_exclusion {p : V} (hp : p∈chartDomain) (sample : IIDSample P (law p))
    (M H : ℝ) :
    ∃ A>0, Excludes P (meanGap sample chartLog p)
      {q ∈ chartDomain | |(project q) 0|≤M ∧ |(project q) 1|≤H ∧
        (q 1<A ∨ q 2<A)} 1 := by
  letI := probability hp
  let L := (∫ x, chartLog x p ∂law p)-2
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
    {w | L+1 ≤ empiricalMean sample (fun x ↦ chartLog x p) n w} ∩
    {w | b ≤ empiricalMean sample (leftTail M) n w} ∩
    {w | b ≤ empiricalMean sample (rightTail M) n w}
  have mm {f : ℝ → ℝ} (hf : Measurable f) (n : ℕ) : AEMeasurable (empiricalMean sample f n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ hf.comp_aemeasurable (sample.law i).aemeasurable).const_smul (n:ℝ)⁻¹
  have hmG (n : ℕ) : NullMeasurableSet (G n) P := by
    have h₀ : MeasurableSet {w : Ω | 0<n} := by by_cases hn : 0<n <;> simp [hn]
    exact ((h₀.nullMeasurableSet.inter (nullMeasurableSet_le aemeasurable_const (mm (chartLog_continuous hp).measurable n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hlm n))).inter
      (nullMeasurableSet_le aemeasurable_const (mm hrm n))
  have hev : ∀ᵐ w ∂P, ∀ᶠ n in atTop, w ∈ G n := by
    filter_upwards [sample.empiricalMean_tendsto_ae (chartLog_continuous hp).measurable (truth_log_integrable hp),
      sample.empiricalMean_tendsto_ae hlm hli,sample.empiricalMean_tendsto_ae hrm hri]
      with w ht hl' hr'
    have hL : L+1 < ∫ x,chartLog x p ∂law p := by dsimp [L]; linarith
    have hbl : b < l := by dsimp [b]; linarith [min_le_left l r]
    have hbr : b < r := by dsimp [b]; linarith [min_le_right l r]
    filter_upwards [eventually_gt_atTop (0:ℕ),ht.eventually_const_lt hL,
      hl'.eventually_const_lt hbl,hr'.eventually_const_lt hbr] with n hn ht' hl'' hr''
    exact ⟨⟨⟨hn,ht'.le⟩,hl''.le⟩,hr''.le⟩
  refine ⟨A,hA,G,nullEvent_failure hmG hev,?_⟩
  intro n w hw q hq
  have hn := hw.1.1.1
  have htruth := hw.1.1.2
  let t := q
  have ht := hq.1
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
    have h := side_upper B₀ hB (ht) i hi x
    change log (1^2/2)-2*log (t i)≤penalty x t i at hpen
    norm_num at hpen
    dsimp [B]
    linarith [h, (abs_le.mp hwid).1]
  have hbase (x : ℝ) : chartLog x q≤B+H := by
    have h := nuisance_upper B₀ hB hq.1 x
    have hn := StudentSmallDf.penalty_nonneg x (project q)
    have hh := (abs_le.mp hq.2.2.1).1
    dsimp [B]
    linarith
  have hpoint (x : ℝ) : chartLog x q≤B+H+
      D*(if t 1<A then leftTail M x else rightTail M x) := by
    by_cases ha : t 1<A
    · rw [ite_eq_left ha]
      by_cases hx : x∈Iio (-M-1)
      · have hx' : x< -M-1 := hx
        have hdist : x-t 0≤ -1 := by linarith [(abs_le.mp hm).1]
        rw [leftTail,indicator_of_mem hx,mul_one]
        change chartLog x t≤_
        rw [chartLog,ite_eq_left (by linarith : x<t 0)]
        exact hsmall 1 (Or.inl rfl) ha x (by rw [abs_of_nonpos (by linarith : x-t 0≤0)]; linarith)
      · rw [leftTail,indicator_of_notMem hx,mul_zero,add_zero]
        exact hbase x
    · rw [ite_eq_right ha]
      have hb' : t 2<A := hq.2.2.2.resolve_left ha
      by_cases hx : x∈Ioi (M+1)
      · have hx' : M+1<x := hx
        have hdist : 1≤x-t 0 := by linarith [(abs_le.mp hm).2]
        rw [rightTail,indicator_of_mem hx,mul_one]
        change chartLog x t≤_
        rw [chartLog,ite_eq_right (by linarith : ¬x<t 0)]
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
  change empiricalMean sample (fun x ↦ chartLog x q) n w ≤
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
  change L+1≤empiricalMean sample (fun x ↦ chartLog x p) n w at htruth
  linarith only [htruth,hmean,hd,hh]



theorem excludes_outside_ball {p : V} (hp : p∈chartDomain) (sample : IIDSample P (law p))
    {r : ℝ} (hr : 0<r) :
    ∃ δ>0, Excludes P (meanGap sample chartLog p) (chartDomain \ Metric.ball p r) δ := by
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
  let A := K ∩ {q | r≤dist q p}
  have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
  have hpA : p∉A := by
    intro h
    have hh : r≤dist p p := h.2
    simpa [not_le.mpr hr] using hh
  obtain ⟨δ,hδ,hW⟩ := compact_chart_excludes hp sample hK hA inter_subset_left hKD hpA
  refine ⟨min (min 1 1) δ,lt_min (lt_min one_pos one_pos) hδ,((hE.union hS).union hW).mono ?_ le_rfl⟩
  intro q hq
  by_cases hN : |(project q) 0|≤M ∧ |(project q) 1|≤H
  · by_cases hs' : q 1<a ∨ q 2<a
    · exact Or.inl (Or.inr ⟨hq.1,hN.1,hN.2,hs'⟩)
    · right
      refine ⟨?_,?_⟩
      · have ht := hq.1
        have hwidth : q 1+q 2≤exp H := by
          have h := exp_le_exp.mpr (abs_le.mp hN.2).2
          change exp (log (q 1+q 2))≤exp H at h
          rwa [exp_log (add_pos ht.1 ht.2.1)] at h
        exact ⟨hN.1,not_lt.mp (fun h ↦ hs' (Or.inl h)),by linarith [ht.2.1],
          not_lt.mp (fun h ↦ hs' (Or.inr h)),by linarith [ht.1],ht.2.2.1,ht.2.2.2⟩
      · exact le_of_not_gt (fun hh ↦ hq.2 (Metric.mem_ball.mpr hh))
  · exact Or.inl (Or.inl ⟨hq.1,hN⟩)


/-- Consistency is valid at both shape endpoints, and for any held slice
contained in the closed chart, provided the fitted criterion is at least
the truth value up to a vanishing empirical-mean slack. -/
theorem consistent_near {p : V} (hp : p∈chartDomain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    {slack : ℕ → Ω → ℝ} (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ chartDomain ∧
      meanGap sample chartLog p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K := chartDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,?_,?_⟩ <;> simp
  · intro ε hε
    obtain ⟨δ,hδ,h⟩ := excludes_outside_ball hp sample hε
    exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩

theorem consistent {p : V} (hp : p∈chartDomain)
    {D : Set V} (hD : D⊆chartDomain) (ht : p∈D)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample chartLog D m) :
    Consistent P m.estimate p := by
  apply consistent_near hp sample m (slack := fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simpa [not_le.mpr hε] using (tendsto_const_nhds : Tendsto (fun _ : ℕ ↦ (0:ℝ≥0∞)) atTop (𝓝 0))
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw h
    apply hw
    refine ⟨hD h.1,?_⟩
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ * sampleLogLikelihood sample chartLog n w p -
      (n:ℝ)⁻¹ * sampleLogLikelihood sample chartLog n w (m.estimate n w) ≤ 0
    linarith only [mul_le_mul_of_nonneg_left (h.2 ht) (show 0≤(n:ℝ)⁻¹ by positivity)]

end Asymptotics.TwoPieceStudentFace
