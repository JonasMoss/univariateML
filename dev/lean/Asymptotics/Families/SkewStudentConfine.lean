module

public import Asymptotics.Families.SkewStudentCDF
public import Asymptotics.Families.StudentNuisance
import all UnivariateML.Family.StudentSkew
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

/-! # Skew Student truth law and joint nuisance exclusion -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.SkewStudentCDF

open UnivariateML.StudentSkew (studentCDF cdf_pos cdf_continuous cdf_normal_moving)
open StudentCommon (normalizer)

def fitDomain : Set V := {p | 0 < p 1 ∧ 1 ≤ p 3}

theorem fitDomain_subset : fitDomain ⊆ physicalDomain := fun p hp ↦ ⟨hp.1,zero_lt_one.trans_le hp.2⟩

def boundedFitDomain (T : ℝ) : Set V :=
  {p | p ∈ physicalDomain ∧ (p 3)⁻¹≤T}

theorem boundedFitDomain_subset (T : ℝ) : boundedFitDomain T ⊆ physicalDomain :=
  fun _ hp ↦ hp.1

theorem fitDomain_eq_bounded : fitDomain=boundedFitDomain 1 := by
  ext p
  constructor
  · intro hp
    exact ⟨fitDomain_subset hp,inv_le_one_of_one_le₀ hp.2⟩
  · intro hp
    exact ⟨hp.1.1,(inv_le_one₀ hp.1.2).mp hp.2⟩

theorem density_continuous {p : V} (hp : p ∈ physicalDomain) : Continuous (fun x ↦ density x p) := by
  have harg : Continuous (arg (p 3) (p 2)) := by
    unfold arg
    exact (continuous_const.mul continuous_id).mul
      ((continuous_const.div (continuous_const.add (continuous_id.pow 2))
        (fun z ↦ by change p 3+z^2 ≠ 0; positivity [hp.2])).sqrt)
  have hk : Continuous (kernel (p 3) (p 2)) :=
    (UnivariateML.StudentSkew.student_continuous hp.2).mul
      ((cdf_continuous (by linarith [hp.2] : 0 < p 3+1)).comp harg)
  exact (hk.comp ((continuous_id.sub continuous_const).div_const _)).const_mul _

theorem density_measurable {p : V} (hp : p ∈ physicalDomain) :
    Measurable (fun x ↦ density x p) := (density_continuous hp).measurable

theorem logDensity_continuous {p : V} (hp : p ∈ physicalDomain) : Continuous (fun x ↦ logDensity x p) :=
  (density_continuous hp).log (fun x ↦ (density_pos x hp).ne')

noncomputable def law (p : V) : Measure ℝ := volume.withDensity (fun x ↦ ENNReal.ofReal (density x p))

theorem density_integrable {p : V} (hp : p ∈ physicalDomain) : Integrable (fun x ↦ density x p) :=
  Integrable.of_integral_ne_zero ((density_integral hp).trans_ne one_ne_zero)

theorem probability {p : V} (hp : p ∈ physicalDomain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law,withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal (density_integrable hp)
      (ae_of_all _ fun x ↦ (density_pos x hp).le),density_integral hp,ENNReal.ofReal_one]

theorem law_null_iff {p : V} (hp : p ∈ physicalDomain) (S : Set ℝ) :
    law p S=0 ↔ volume S=0 := by
  rw [law,withDensity_apply_eq_zero (density_measurable hp).ennreal_ofReal]
  have he : {x | ENNReal.ofReal (density x p) ≠ 0}=univ := by
    ext x
    simp [density_pos x hp]
  rw [he,univ_inter]

theorem integrable_law_iff {p : V} (hp : p ∈ physicalDomain) (f : ℝ → ℝ) :
    Integrable f (law p) ↔ Integrable (fun x ↦ density x p*f x) := by
  rw [law,integrable_withDensity_iff_integrable_smul' (density_measurable hp).ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos _ hp).le,smul_eq_mul]

theorem truth_log_integrable {p : V} (hp : p ∈ physicalDomain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  letI := probability hp
  let t := studentProject p
  have ht : t ∈ StudentSmallDf.posDomain := inv_pos.mpr hp.2
  have hi := StudentSmallDf.logarithm_integrable_truth ht
  have hls : Integrable (fun x ↦ Face.StudentT.logDensity x t) (law p) := by
    rw [StudentCommon.integrable_law_iff] at hi
    rw [integrable_law_iff hp]
    apply (hi.norm.const_mul 2).mono'
      ((density_measurable hp).mul (StudentCommon.measurable_logDensity t)).aestronglyMeasurable
    filter_upwards [] with x
    change ‖density x p*Face.StudentT.logDensity x t‖ ≤ 2*‖StudentCommon.density t x*Face.StudentT.logDensity x t‖
    rw [Real.norm_eq_abs,abs_mul,abs_of_pos (density_pos x hp)]
    simpa [Real.norm_eq_abs,abs_of_nonneg (show 0 ≤ StudentCommon.density t x from (exp_pos _).le),
      mul_assoc] using mul_le_mul_of_nonneg_right (density_upper x hp) (abs_nonneg (Face.StudentT.logDensity x t))
  let M := |p 2| * sqrt (p 3+1)
  let K := {p 3+1} ×ˢ Icc (-M) M
  have hK : IsCompact K := isCompact_singleton.prod isCompact_Icc
  have hKD : K ⊆ domain := by
    intro q hq
    have hq' : q.1=p 3+1 := hq.1
    change 0 < q.1
    rw [hq']
    linarith [hp.2]
  obtain ⟨c,hc,hcmin⟩ := cdf_compact_lower hK hKD
  have hcorr (x : ℝ) : |correction (p,observation x)| ≤ |log 2|+|log c| := by
    rw [correction,extendedArg_eq x hp]
    let v := arg (p 3) (p 2) ((x-p 0)/p 1)
    have hmem : (p 3+1,v) ∈ K := ⟨rfl,abs_le.mp (argument_bound hp.2 _ _)⟩
    have hl := log_le_log hc (hcmin _ hmem)
    have hv := log_nonpos (cdf_pos (by linarith [hp.2] : 0 < p 3+1) v).le
      (cdf_le_one (by linarith [hp.2] : 0 < p 3+1) v)
    change |log 2+log (studentCDF (p 3+1) v)|≤_
    refine (abs_add_le _ _).trans ?_
    rw [abs_of_nonpos hv]
    linarith [neg_abs_le (log c)]
  have hm : Measurable (fun x ↦ correction (p,observation x)) := by
    have hEq : (fun x ↦ correction (p,observation x)) =
        fun x ↦ logDensity x p-Face.StudentT.logDensity x t := by
      funext x
      rw [logDensity_eq x hp]
      ring
    rw [hEq]
    exact (logDensity_continuous hp).measurable.sub (StudentCommon.measurable_logDensity t)
  have hci : Integrable (fun x ↦ correction (p,observation x)) (law p) :=
    (integrable_const _).mono' hm.aestronglyMeasurable (ae_of_all _ fun x ↦ by
      simpa [Real.norm_eq_abs] using hcorr x)
  apply (hls.add hci).congr
  filter_upwards [] with x
  exact (logDensity_eq x hp).symm

theorem interval_bound {p : V} (hp : p ∈ physicalDomain) {C : ℝ}
    (hC : ∀ x, density x p ≤ C) (m d : ℝ) (hd : 0 < d) :
    (law p (Icc (m-2*d) (m+2*d))).toReal ≤ C*(4*d) := by
  let S : Set ℝ := Icc (m-2*d) (m+2*d)
  have hm : MeasurableSet S := measurableSet_Icc
  haveI : IsFiniteMeasure (volume.restrict S) := isFiniteMeasure_restrict.mpr (by simp [S])
  have hi := (density_integrable hp).restrict (s := S)
  have hn : 0 ≤ᵐ[volume.restrict S] fun x ↦ density x p := ae_of_all _ fun x ↦ (density_pos x hp).le
  change (law p S).toReal ≤ _
  rw [law,withDensity_apply _ hm,← ofReal_integral_eq_lintegral_ofReal hi hn,
    ENNReal.toReal_ofReal (integral_nonneg_of_ae hn)]
  calc
    _ ≤ ∫ x in S,C := integral_mono hi (integrable_const C) hC
    _ = _ := by simp [S,Real.volume_Icc,show m+2*d-(m-2*d)=4*d by ring,hd.le,mul_comm] <;> ring <;> simp

theorem logDensity_nuisance_upper {T : ℝ} (hT : 1≤T) : ∃ B : ℝ, ∀ x p, p ∈ boundedFitDomain T →
    logDensity x p ≤ B-(studentProject p) 1-((T⁻¹+1)/2)*StudentSmallDf.tailPenalty x (studentProject p) := by
  obtain ⟨B,hB⟩ := StudentSmallDf.logDensity_upper hT
  refine ⟨B+log 2,fun x p hp ↦ ?_⟩
  have hdom : studentProject p ∈ StudentSmallDf.closedDomain T := by
    change 0 ≤ (p 3)⁻¹ ∧ (p 3)⁻¹ ≤ T
    exact ⟨(inv_pos.mpr hp.1.2).le,hp.2⟩
  have hs := hB x (studentProject p) hdom
  linarith [logDensity_upper x (hp.1)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem nuisance_excludes {T : ℝ} (hT : 1≤T) {p : V} (hp : p ∈ physicalDomain) (sample : IIDSample P (law p)) :
    ∃ M H : ℝ, 0 ≤ M ∧ 0 ≤ H ∧ Excludes P (meanGap sample logDensity p)
      (boundedFitDomain T \ {q | |q 0| ≤ M ∧ |log (q 1)| ≤ H}) 1 := by
  letI := probability hp
  obtain ⟨B,hB⟩ := logDensity_nuisance_upper hT
  obtain ⟨a,ha,C,hC,hD⟩ := StudentSmallDf.compact_density_envelope
    (K := {studentProject p}) isCompact_singleton (singleton_subset_iff.mpr (inv_pos.mpr hp.2))
  have hpeak (x : ℝ) : density x p ≤ 2*C := by
    refine (density_upper x hp).trans ?_
    have hh := hD x (studentProject p) (mem_singleton _)
    have hpow : (1+x^2)^(-a) ≤ 1 := rpow_le_one_of_one_le_of_nonpos (by linarith [sq_nonneg x]) (by linarith)
    have h := hh.trans (mul_le_of_le_one_right hC.le hpow)
    linarith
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
  have hc : 1/2<a₀*b := by
    have hh : a₀*b=a₀/2+1/4 := by dsimp [b]; field_simp [show a₀≠0 by linarith]; ring
    linarith
  obtain ⟨M,hM,hbulk⟩ := StudentNuisance.bulkWeight_mean (ν := law p) hbe
  obtain ⟨d,hd,haway⟩ := StudentNuisance.awayWeight_mean (show 0<2*C by positivity)
    (interval_bound hp hpeak) hbe
  exact StudentNuisance.nuisance_exclusion sample logDensity p (boundedFitDomain T) studentProject
    (logDensity_continuous hp).measurable (truth_log_integrable hp)
    (a₀ := a₀) (by linarith) hB hb he hc hM hd hbulk haway

/-- Uniform wrong-tail CDF bound for all df at least one. This includes
arbitrarily large df, rather than just a compact interval of raw df. -/
theorem cdf_uniform_small {ε : ℝ} (he : 0 < ε) :
    ∃ R > (0:ℝ), ∀ v ≥ (1:ℝ), ∀ z ≤ -R, studentCDF v z < ε := by
  let q (t : ℝ) : StudentCommon.V := WithLp.toLp 2 ![0,0,t]
  have hq : Continuous q := (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
    (continuous_pi fun i ↦ by fin_cases i <;> first | exact continuous_const | exact continuous_id)
  let K := q '' Icc (0:ℝ) 1
  have hK : IsCompact K := isCompact_Icc.image hq
  have hKD : K ⊆ StudentSmallDf.closedDomain 1 := by
    rintro _ ⟨t,ht,rfl⟩
    exact ht
  obtain ⟨C,hC,hD⟩ := StudentSmallDf.compact_density_closed le_rfl hK hKD
  let F (x : ℝ) := C*(1+x^2)^(-(1:ℝ))
  have hi : Integrable F := by
    simpa [F,StudentSmallDf.weight,rpow_zero] using
      (StudentSmallDf.weighted_kernel_integrable (a := 1) (b := 0) (by norm_num)).const_mul C
  have hlim : Tendsto (fun z : ℝ ↦ ∫ x in Iic z,F x) atBot (𝓝 0) :=
    tendsto_integral_Iic_zero (f := F) (μ := volume) (a := id) tendsto_id
  obtain ⟨w,hw⟩ := eventually_atBot.mp (hlim.eventually (Iio_mem_nhds he))
  refine ⟨|w|+1,by positivity,fun v hv z hz ↦ ?_⟩
  have htv : 0 < v := zero_lt_one.trans_le hv
  have ht : v⁻¹ ∈ Icc (0:ℝ) 1 := ⟨(inv_pos.mpr htv).le,inv_le_one_of_one_le₀ hv⟩
  have hpoint (x : ℝ) : UnivariateML.TDist.density 0 v 1 x ≤ F x := by
    have hh := hD x (q v⁻¹) ⟨v⁻¹,ht,rfl⟩
    have hd := StudentSmallDf.logDensity_eq_tdist x (q := q v⁻¹) (inv_pos.mpr htv)
    have he : StudentCommon.density (q v⁻¹) x=UnivariateML.TDist.density 0 v 1 x := by
      simpa [StudentCommon.density,q,inv_inv,exp_zero] using hd
    rw [he] at hh
    simpa [F] using hh
  have hh := integral_mono (μ := volume.restrict (Iic z)) (UnivariateML.StudentSkew.student_integrable htv).integrableOn
    hi.integrableOn hpoint
  unfold studentCDF
  rw [density_mass htv,div_one]
  exact hh.trans_lt (hw z (by linarith [neg_abs_le w]))

theorem argument_abs_lower {v : ℝ} (hv : 0 < v) (z : ℝ) :
    min 1 |z| ≤ |z| * sqrt ((v+1)/(v+z^2)) := by
  have hD : 0 < v+z^2 := by positivity
  have hN : 0 ≤ (v+1)/(v+z^2) := by positivity
  apply (sq_le_sq₀ (le_min zero_le_one (abs_nonneg _)) (by positivity)).mp
  rw [mul_pow,sq_abs,sq_sqrt hN]
  by_cases hz : |z| ≤ 1
  · rw [min_eq_right hz,sq_abs]
    have hz2 : z^2 ≤ 1 := by simpa using pow_le_pow_left₀ (abs_nonneg z) hz 2
    have h : 1 ≤ (v+1)/(v+z^2) := (le_div_iff₀ hD).mpr (by linarith)
    exact le_mul_of_one_le_right (sq_nonneg z) h
  · rw [min_eq_left (le_of_not_ge hz)]
    have hz2 : 1 ≤ z^2 := by simpa using pow_le_pow_left₀ zero_le_one (le_of_not_ge hz) 2
    rw [one_pow,← mul_div_assoc]
    apply (le_div_iff₀ hD).mpr
    nlinarith [mul_nonneg hv.le (sub_nonneg.mpr hz2)]

theorem tail_mass_positive {p : V} (hp : p ∈ physicalDomain) (a : ℝ) :
    0 < (law p).real (Iio a) ∧ 0 < (law p).real (Ioi a) := by
  letI := probability hp
  constructor
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Iio.measure_pos volume ⟨a-1,by simp⟩).ne' ((law_null_iff hp _).mp h)
  · apply ENNReal.toReal_pos (fun h ↦ ?_) (measure_ne_top _ _)
    exact (isOpen_Ioi.measure_pos volume ⟨a+1,by simp⟩).ne' ((law_null_iff hp _).mp h)

noncomputable def leftTail (M x : ℝ) := (Iio (-M-1)).indicator (fun _ ↦ (1:ℝ)) x
noncomputable def rightTail (M x : ℝ) := (Ioi (M+1)).indicator (fun _ ↦ (1:ℝ)) x

theorem slant_exclusion {T : ℝ} (hT : 1≤T) {p : V} (hp : p ∈ physicalDomain) (sample : IIDSample P (law p))
    {M H : ℝ} (hM : 0 ≤ M) (hH : 0 ≤ H) :
    ∃ A > (0:ℝ), Excludes P (meanGap sample logDensity p)
      {q ∈ boundedFitDomain T | |q 0| ≤ M ∧ |log (q 1)| ≤ H ∧ A < |q 2|} 1 := by
  letI := probability hp
  obtain ⟨B,hB⟩ := StudentSmallDf.logDensity_upper hT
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
  have hb : 0 < b := half_pos (lt_min hl hr)
  let k := min 1 (exp (-H))
  have hk : 0 < k := lt_min one_pos (exp_pos _)
  let D := min (-1) ((L-B-H-log 2-1)/b)
  obtain ⟨R,hR,hsmall⟩ := cdf_uniform_small (exp_pos D)
  let A := R/k
  have hA : 0 < A := div_pos hR hk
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
  have hdom := hq.1.1
  have hs : 0 < q 1 := hdom.1
  have hv : 0 < q 3 := hdom.2
  have hv1 : 1 ≤ q 3+1 := by linarith [hv]
  have hscale : q 1 ≤ exp H := by
    have hh := exp_le_exp.mpr (abs_le.mp hq.2.2.1).2
    rwa [exp_log hs] at hh
  have hscale' : exp (-H) ≤ (q 1)⁻¹ := by
    rw [exp_neg]
    exact inv_anti₀ hs hscale
  have hR' : R < |q 2| * k := (div_lt_iff₀ hk).mp hq.2.2.2
  let f (x : ℝ) := log (studentCDF (q 3+1) (arg (q 3) (q 2) ((x-q 0)/q 1)))
  have hneg (x : ℝ) : f x ≤ 0 := log_nonpos (cdf_pos (by linarith [hv]) _).le (cdf_le_one (by linarith [hv]) _)
  have hpoint (x : ℝ) : f x ≤ D*(if 0 ≤ q 2 then leftTail M x else rightTail M x) := by
    let y := (x-q 0)/q 1
    have hbad (hy : exp (-H) ≤ |y|) (hsign : q 2*y ≤ 0) : f x ≤ D := by
      have hlow := argument_abs_lower hv y
      have hk' : k ≤ min 1 |y| := min_le_min le_rfl hy
      have hargabs : R < |arg (q 3) (q 2) y| := by
        unfold arg
        rw [abs_mul,abs_mul,abs_of_nonneg (sqrt_nonneg _),mul_assoc]
        exact hR'.trans_le (mul_le_mul_of_nonneg_left (hk'.trans hlow) (abs_nonneg _))
      have hargneg : arg (q 3) (q 2) y ≤ 0 := mul_nonpos_of_nonpos_of_nonneg hsign (sqrt_nonneg _)
      rw [abs_of_nonpos hargneg] at hargabs
      have hh := hsmall (q 3+1) hv1 (arg (q 3) (q 2) y) (by linarith)
      change log (studentCDF (q 3+1) (arg (q 3) (q 2) y)) ≤ D
      rw [← log_exp D]
      exact log_le_log (cdf_pos (by linarith [hv]) _) hh.le
    by_cases hsign : 0 ≤ q 2
    · rw [if_pos hsign]
      by_cases hx : x ∈ Iio (-M-1)
      · have hx' : x < -M-1 := hx
        have hdist : x-q 0 ≤ -1 := by linarith [(abs_le.mp hq.2.1).1]
        have hy : y ≤ -(q 1)⁻¹ := by
          dsimp [y]
          simpa [div_eq_mul_inv] using mul_le_mul_of_nonneg_right hdist (inv_nonneg.mpr hs.le)
        have hyle : y ≤ 0 := hy.trans (neg_nonpos.mpr (inv_nonneg.mpr hs.le))
        rw [leftTail,indicator_of_mem hx,mul_one]
        exact hbad (by rw [abs_of_nonpos hyle]; linarith) (mul_nonpos_of_nonneg_of_nonpos hsign hyle)
      · rw [leftTail,indicator_of_notMem hx,mul_zero]
        exact hneg x
    · rw [if_neg hsign]
      by_cases hx : x ∈ Ioi (M+1)
      · have hx' : M+1 < x := hx
        have hdist : 1 ≤ x-q 0 := by linarith [(abs_le.mp hq.2.1).2]
        have hy : (q 1)⁻¹ ≤ y := by
          dsimp [y]
          simpa [div_eq_mul_inv] using mul_le_mul_of_nonneg_right hdist (inv_nonneg.mpr hs.le)
        have hyle : 0 ≤ y := (inv_pos.mpr hs).le.trans hy
        rw [rightTail,indicator_of_mem hx,mul_one]
        exact hbad (by rw [abs_of_nonneg hyle]; linarith) (mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge hsign) hyle)
      · rw [rightTail,indicator_of_notMem hx,mul_zero]
        exact hneg x
  have hD : D ≤ 0 := (min_le_left _ _).trans (by norm_num)
  have havg : empiricalMean sample f n w ≤ D*b := by
    have h := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
      (fun i _ ↦ hpoint (sample.obs i w))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
    change empiricalMean sample f n w ≤
      empiricalMean sample (fun x ↦ D*(if 0 ≤ q 2 then leftTail M x else rightTail M x)) n w at h
    have he : empiricalMean sample (fun x ↦ D*(if 0 ≤ q 2 then leftTail M x else rightTail M x)) n w =
      D*empiricalMean sample (fun x ↦ if 0 ≤ q 2 then leftTail M x else rightTail M x) n w := by
      simp [empiricalMean,smul_eq_mul,← Finset.mul_sum]; ring
    rw [he] at h
    by_cases hsign : 0 ≤ q 2
    · simp only [hsign,ite_true] at h
      exact h.trans (mul_le_mul_of_nonpos_left hw.1.2 hD)
    · simp only [hsign,ite_false] at h
      exact h.trans (mul_le_mul_of_nonpos_left hw.2 hD)
  have hup (x : ℝ) : logDensity x q ≤ B+H+log 2+f x := by
    rw [logDensity_eq x hdom,correction,extendedArg_eq x hdom]
    have ht : studentProject q ∈ StudentSmallDf.closedDomain T := by
      change 0 ≤ (q 3)⁻¹ ∧ (q 3)⁻¹ ≤ T
      exact ⟨(inv_pos.mpr hv).le,hq.1.2⟩
    have h := hB x (studentProject q) ht
    have hnon := StudentSmallDf.penalty_nonneg x (studentProject q)
    have hscale := (abs_le.mp hq.2.2.1).1
    change B-(log (q 1))-((T⁻¹+1)/2)*StudentSmallDf.tailPenalty x (studentProject q) ≥ _ at h
    have hh : 0≤((T⁻¹+1)/2)*StudentSmallDf.tailPenalty x (studentProject q) :=
      mul_nonneg (by positivity [show 0<T by linarith]) hnon
    change _+ (log 2+f x) ≤ _
    linarith
  have hmean := mul_le_mul_of_nonneg_left (Finset.sum_le_sum (s := Finset.range n)
    (fun i _ ↦ hup (sample.obs i w))) (by positivity : 0 ≤ (n:ℝ)⁻¹)
  change empiricalMean sample (fun x ↦ logDensity x q) n w ≤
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
  change L+1 ≤ empiricalMean sample (fun x ↦ logDensity x p) n w at htruth
  linarith

end Asymptotics.SkewStudentCDF
