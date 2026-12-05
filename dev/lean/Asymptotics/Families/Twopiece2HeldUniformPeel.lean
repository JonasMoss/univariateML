module
public import Asymptotics.Families.GedUniformExperiment
public import Asymptotics.Families.GedUniformHeldMoments
import all Asymptotics.Threshold.Uniform
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Probability.Moments.Variance

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2HeldUniformPeel
open Threshold GedUniformHeldMoments

noncomputable def radial (μ ρ x : ℝ) := |x-μ|/ρ

theorem radial_nonneg {ρ : ℝ} (hρ : 0<ρ) (μ x : ℝ) : 0≤radial μ ρ x :=
  div_nonneg (abs_nonneg _) hρ.le

theorem uniform_support {μ ρ : ℝ} (hρ : 0<ρ) :
    ∀ᵐ x ∂uniformLaw (μ-ρ) (μ+ρ), x∈Ioo (μ-ρ) (μ+ρ) := by
  rw [ae_iff]
  change uniformLaw (μ-ρ) (μ+ρ) (Ioo (μ-ρ) (μ+ρ))ᶜ=0
  rw [uniformLaw,smul_apply,Measure.restrict_apply measurableSet_Ioo.compl,
      compl_inter_self,measure_empty,smul_zero]

theorem radial_le_one {μ ρ x : ℝ} (hρ : 0<ρ) (hx : x∈Ioo (μ-ρ) (μ+ρ)) :
    radial μ ρ x≤1 := (div_le_one hρ).2
  (abs_le.mpr ⟨by linarith [hx.1],by linarith [hx.2]⟩)

theorem radial_power_integral {μ ρ v : ℝ} (hρ : 0<ρ) (hv : 0≤v) :
    (∫ x,radial μ ρ x ^ v ∂uniformLaw (μ-ρ) (μ+ρ))=1/(v+1) := by
  have hI : IntegrableOn (fun r : ℝ ↦ r^v) (Ioo 0 1) := by
    apply (integrable_const (1:ℝ)).mono' (by fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    rw [Real.norm_of_nonneg (rpow_nonneg hx.1.le _)]
    exact rpow_le_one hx.1.le hx.2.le hv
  have h := GedUniformExperiment.integral_two_sides (m:=μ) hρ hρ
    (fun r ↦ r^v) (fun r ↦ r^v) hI hI
  have he : (fun x ↦ radial μ ρ x^v) =
      (fun x ↦ if x<μ then ((μ-x)/ρ)^v else ((x-μ)/ρ)^v) := by
    funext x
    unfold radial
    by_cases hx : x<μ
    · rw [ite_eq_left hx,abs_of_nonpos (sub_nonpos.mpr hx.le),neg_sub]
    · rw [ite_eq_right hx,abs_of_nonneg (sub_nonneg.mpr (le_of_not_gt hx))]
  rw [he,h,← integral_Ioc_eq_integral_Ioo,
    ← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1),
    integral_rpow (Or.inl (by linarith)),one_rpow,zero_rpow (by linarith : v+1≠0)]
  field_simp [hρ.ne',show v+1≠0 by linarith]
  ring

noncomputable def powerSum {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ ρ : ℝ} (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (n : ℕ) (v : ℝ) (w : Ω) :=
  ∑ i∈Finset.range n,(radial μ ρ (sample.obs i w))^v

/-- First and second moment bound for the true radial power loss,
uniformly in the finite shape. -/
theorem powerSum_moments {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) {v : ℝ} (hv : 0≤v) :
    MemLp (powerSum sample n v) 2 P ∧
      (∫ w,powerSum sample n v w ∂P)=(n:ℝ)/(v+1) ∧
      variance (powerSum sample n v) P≤(n:ℝ)/(v+1) := by
  let _ := uniformLaw_probability (show μ-ρ<μ+ρ by linarith)
  let f (x : ℝ) := (radial μ ρ x)^v
  let X (i : ℕ) (w : Ω) := f (sample.obs i w)
  have hf : Measurable f := by unfold f radial; fun_prop
  have hbound : ∀ᵐ x ∂uniformLaw (μ-ρ) (μ+ρ), ‖f x‖≤1 := by
    filter_upwards [uniform_support (μ:=μ) hρ] with x hx
    rw [Real.norm_of_nonneg (rpow_nonneg (radial_nonneg hρ μ x) _)]
    exact rpow_le_one (radial_nonneg hρ μ x) (radial_le_one hρ hx) hv
  have hLp : MemLp f 2 (uniformLaw (μ-ρ) (μ+ρ)) :=
    MemLp.of_bound hf.aestronglyMeasurable 1 hbound
  have hX (i : ℕ) : MemLp (X i) 2 P := (sample.law i).memLp_fun_comp hLp
  have hmean (i : ℕ) : (∫ w,X i w ∂P)=1/(v+1) :=
    ((sample.law i).integral_comp hf.aestronglyMeasurable).trans (radial_power_integral hρ hv)
  have hs (i : ℕ) : (∫ w,X i w^2 ∂P)≤1/(v+1) := by
    have he : (∫ w,X i w^2 ∂P)=∫ x,f x^2 ∂uniformLaw (μ-ρ) (μ+ρ) :=
      (sample.law i).integral_comp (hf.pow_const 2).aestronglyMeasurable
    rw [he]
    have hI := (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mp hLp
    have h := integral_mono_ae hI (hLp.integrable one_le_two) (by
      filter_upwards [uniform_support (μ:=μ) hρ] with x hx
      have h0 : 0≤f x := rpow_nonneg (radial_nonneg hρ μ x) _
      have h1 : f x≤1 := rpow_le_one (radial_nonneg hρ μ x) (radial_le_one hρ hx) hv
      nlinarith [mul_nonneg h0 (sub_nonneg.mpr h1)])
    exact h.trans_eq (radial_power_integral hρ hv)
  have hind : iIndepFun X P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he : powerSum sample n v=∑ i∈Finset.range n,X i := by
    funext w
    simp [powerSum,X,f,Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i),?_,?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hmean,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _ ≤ ∑ i∈Finset.range n,1/(v+1) := by
        apply Finset.sum_le_sum
        intro i hi
        rw [variance_eq_sub (hX i)]
        exact (sub_le_self _ (sq_nonneg _)).trans (hs i)
      _ = _ := by simp [nsmul_eq_mul,div_eq_mul_inv]

/-- Lower-tail bound, on the scale of its mean rather than the
central-limit scale. -/
theorem powerSum_lower_tail {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {v : ℝ} (hv : 0≤v) :
    P {w | powerSum sample n v w < (n:ℝ)/(2*(v+1))}≤ENNReal.ofReal (4*(v+1)/n) := by
  obtain ⟨hL,hm,hV⟩ := powerSum_moments hρ sample n hv
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hv' : 0<v+1 := by linarith
  let c := (n:ℝ)/(2*(v+1))
  have hc : 0<c := by dsimp [c]; positivity
  have h := meas_ge_le_variance_div_sq hL hc
  rw [hm] at h
  refine (measure_mono (t:={w | c≤|powerSum sample n v w-(n:ℝ)/(v+1)|}) ?_).trans
    (h.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro w hw
    have h1 : c<powerSum sample n v w*(-1)+(n:ℝ)/(v+1) := by
      change powerSum sample n v w<c at hw
      have he : (n:ℝ)/(v+1)=2*c := by dsimp [c]; field_simp [hv'.ne']
      linarith
    exact h1.le.trans (by rw [show powerSum sample n v w*(-1)+(n:ℝ)/(v+1)=
      -(powerSum sample n v w-(n:ℝ)/(v+1)) by ring]; exact neg_le_abs _)
  · calc
      _ ≤ ((n:ℝ)/(v+1))/c^2 := div_le_div_of_nonneg_right hV (sq_nonneg _)
      _ = _ := by dsimp [c]; field_simp [hn'.ne',hv'.ne']; ring


/-- Geometric peeling gives a relative lower bound simultaneously
for every shape between one and n/B. Its failure probability is O(1/B),
uniformly over sample sizes. -/
theorem uniform_relative_lower {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/B ∧
      powerSum sample n v w < (n:ℝ)/(6*v)}≤ENNReal.ofReal (16/B) := by
  let vk (k : ℕ) := (n:ℝ)/(B*2^k)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let Bad (k : ℕ) : Set Ω := {w | 1≤vk k ∧
    powerSum sample n (vk k) w < (n:ℝ)/(2*(vk k+1))}
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal (8/B)*(2⁻¹:ℝ≥0∞)^k := by
    by_cases h : 1≤vk k
    · have hsub : Bad k⊆{w | powerSum sample n (vk k) w < (n:ℝ)/(2*(vk k+1))} :=
        fun w hw ↦ hw.2
      refine (measure_mono hsub).trans ((powerSum_lower_tail hρ sample hn (by linarith : 0≤vk k)).trans ?_)
      have hp : 0<(2:ℝ)^k := by positivity
      have he : 8/B*(2⁻¹:ℝ)^k=8/(B*2^k) := by rw [inv_pow]; field_simp [hB.ne',hp.ne']
      rw [show (2⁻¹:ℝ≥0∞)=ENNReal.ofReal ((2:ℝ)⁻¹) by rw [ENNReal.ofReal_inv_of_pos (by norm_num)]; norm_num,← ENNReal.ofReal_pow (by norm_num : (0:ℝ)≤2⁻¹),
        ← ENNReal.ofReal_mul (by positivity : 0≤8/B),he]
      apply ENNReal.ofReal_le_ofReal
      calc
        _ ≤ 8*vk k/n := div_le_div_of_nonneg_right (by linarith) hn'.le
        _ = _ := by dsimp [vk]; field_simp [hn'.ne',hB.ne',hp.ne']
    · have he : Bad k=∅ := by ext w; simp [Bad,h]
      simp [he]
  have hunion : P (⋃ k, Bad k)≤ENNReal.ofReal (16/B) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal (8/B)*(2⁻¹:ℝ≥0∞)^k := tsum_le_tsum hbad
    _ = _ := by
      rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric_two,
        ← ENNReal.ofReal_ofNat,← ENNReal.ofReal_mul (by positivity : 0≤8/B)]
      congr 1
      ring
  refine (measure_mono_ae ?_).trans hunion
  have hobs (i : ℕ) : ∀ᵐ w ∂P, sample.obs i w∈Ioo (μ-ρ) (μ+ρ) :=
    ((sample.law i).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x∈Ioo (μ-ρ) (μ+ρ)))).mpr
      (uniform_support hρ)
  filter_upwards [ae_all_iff.mpr hobs] with w hw
  rintro ⟨v,hv,hv',hS⟩
  have hvp : 0<v := zero_lt_one.trans_le hv
  have hratio : 1≤(n:ℝ)/(B*v) := (le_div_iff₀ (mul_pos hB hvp)).2 (by
    have h := (le_div_iff₀ hB).mp hv'
    nlinarith)
  obtain ⟨k,hk,hk'⟩ := exists_nat_pow_near hratio (by norm_num : (1:ℝ)<2)
  have hpow : 0<(2:ℝ)^k := by positivity
  have hkv : v≤vk k := by
    dsimp [vk]
    apply (le_div_iff₀ (mul_pos hB hpow)).2
    have hh := (le_div_iff₀ (mul_pos hB hvp)).mp hk
    nlinarith only [hh]
  have hkv' : vk k<2*v := by
    dsimp [vk]
    apply (div_lt_iff₀ (mul_pos hB hpow)).2
    have hh := (div_lt_iff₀ (mul_pos hB hvp)).mp hk'
    rw [pow_succ] at hh
    nlinarith only [hh]
  have hmono : powerSum sample n (vk k) w≤powerSum sample n v w := by
    unfold powerSum
    apply Finset.sum_le_sum
    intro i hi
    have hr := radial_nonneg hρ μ (sample.obs i w)
    have hh := radial_le_one hρ (hw i)
    by_cases hz : radial μ ρ (sample.obs i w)=0
    · simp [hz,zero_rpow hvp.ne',zero_rpow ((hvp.trans_le hkv).ne')]
    · exact rpow_le_rpow_of_exponent_ge (lt_of_le_of_ne hr (Ne.symm hz)) hh hkv
  apply mem_iUnion.mpr
  refine ⟨k,hv.trans hkv,?_⟩
  have hden : 2*(vk k+1)≤6*v := by linarith
  exact (hmono.trans_lt hS).trans_le (div_le_div_of_nonneg_left hn'.le (by linarith [hvp.trans_le hkv]) hden)


/-- Uniform exclusion of the part of the small-inverse-shape region
where n/df is large. The bound applies to actual competitive fits,
not just to a fixed local likelihood path. -/
theorem large_window_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    ∃ V≥1, ∀ B>0, ∀ n : ℕ, 0<n →
      P {w | ∃ v : ℝ, V≤v ∧ v≤(n:ℝ)/B ∧
        0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
          (n:ℝ)*log (2*(sqrt 3*σ))}≤ENNReal.ofReal (16/B) := by
  let ρ := sqrt 3*σ
  have hρ : 0<ρ := by dsimp [ρ]; positivity
  let C := exp (-(eulerMascheroniConstant+1))
  have hC : 0<C := exp_pos _
  have hg : Tendsto (fun t : ℝ ↦ gain t/t) (𝓝[>] 0) (𝓝 0) := by
    simpa [gain_zero,smul_eq_mul,div_eq_mul_inv,mul_comm] using gain_derivative.tendsto_slope_zero_right
  have hw : Tendsto (fun t : ℝ ↦ widthLog t/t) (𝓝[>] 0) (𝓝 eulerMascheroniConstant) := by
    have h : widthLog 0=0 := by simp [widthLog]
    simpa [h,smul_eq_mul,div_eq_mul_inv,mul_comm] using widthLog_derivative.tendsto_slope_zero_right
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (hg.eventually (Iio_mem_nhds (show 0<C/12 by positivity)))
  obtain ⟨d,hd,hd'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (hw.eventually (Iio_mem_nhds (show eulerMascheroniConstant<eulerMascheroniConstant+1 by linarith)))
  let V := max 1 (max δ⁻¹ d⁻¹)
  refine ⟨V,le_max_left _ _,fun B hB n hn ↦ ?_⟩
  refine (measure_mono ?_).trans (uniform_relative_lower hρ sample hn hB)
  rintro w ⟨v,hv,hvB,hcomp⟩
  have hv1 : 1≤v := (le_max_left _ _).trans hv
  have hvp : 0<v := zero_lt_one.trans_le hv1
  have hvt : v⁻¹∈Ioc (0:ℝ) δ := ⟨inv_pos.mpr hvp,by
    have hh := inv_anti₀ (inv_pos.mpr hδ) ((le_max_left δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using hh⟩
  have hvu : v⁻¹∈Ioc (0:ℝ) d := ⟨inv_pos.mpr hvp,by
    have hh := inv_anti₀ (inv_pos.mpr hd) ((le_max_right δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using hh⟩
  have hg' : gain v⁻¹/v⁻¹<C/12 := hδ' hvt
  have hw' : widthLog v⁻¹/v⁻¹<eulerMascheroniConstant+1 := hd' hvu
  rw [div_inv_eq_mul] at hg' hw'
  have hmul : C<exp (-(v*widthLog v⁻¹)) := by
    unfold C
    apply exp_lt_exp.mpr
    linarith only [hw',show widthLog v⁻¹*v=v*widthLog v⁻¹ by ring]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hgain : (n:ℝ)*gain v⁻¹<C*((n:ℝ)/(12*v)) := by
    have h := mul_lt_mul_of_pos_left hg' (div_pos hn' hvp)
    convert h using 1 <;> field_simp [hvp.ne']
  refine ⟨v,hv1,hvB,?_⟩
  by_contra! hS
  rw [held_contrast hvp hσ] at hcomp
  have hEq : (∑ i : Fin n,(|sample.obs i w-μ|/ρ)^v)=powerSum sample n v w := by
    unfold powerSum radial
    exact Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (|sample.obs i w-μ|/ρ)^v) n
  change 0≤(n:ℝ)*gain v⁻¹-exp (-(v*widthLog v⁻¹))*(∑ i : Fin n,(|sample.obs i w-μ|/ρ)^v) at hcomp
  rw [hEq] at hcomp
  have hL := mul_lt_mul hmul hS (show 0<(n:ℝ)/(6*v) by positivity) (exp_pos _).le
  have hdiv : (n:ℝ)/(6*v)=2*((n:ℝ)/(12*v)) := by field_simp [hvp.ne'] <;> norm_num
  rw [hdiv] at hL
  have hpos : 0<C*((n:ℝ)/(12*v)) := by positivity
  nlinarith

end Asymptotics.Twopiece2HeldUniformPeel
