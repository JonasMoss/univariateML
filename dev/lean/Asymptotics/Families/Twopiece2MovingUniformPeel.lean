module
public import Asymptotics.Families.Twopiece2HeldUniformPeel
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece2MovingUniformPeel
open Threshold GedUniformHeldMoments
open Twopiece2HeldUniformPeel (uniform_support)

noncomputable def sideRadial (right : Bool) (μ ρ x : ℝ) :=
  max (if right then (x-μ)/ρ else (μ-x)/ρ) 0

theorem side_nonneg (right : Bool) (μ ρ x : ℝ) : 0≤sideRadial right μ ρ x := le_max_right _ _

theorem side_le_one (right : Bool) {μ ρ x : ℝ} (hρ : 0<ρ) (hx : x∈Ioo (μ-ρ) (μ+ρ)) :
    sideRadial right μ ρ x≤1 := by
  unfold sideRadial
  apply max_le _ zero_le_one
  cases right <;> simp <;> apply (div_le_one hρ).2 <;> linarith [hx.1,hx.2]

theorem side_integral (right : Bool) {μ ρ v : ℝ} (hρ : 0<ρ) (hv : 0<v) :
    (∫ x,sideRadial right μ ρ x ^ v ∂uniformLaw (μ-ρ) (μ+ρ))=1/(2*(v+1)) := by
  have hI : IntegrableOn (fun r : ℝ ↦ r^v) (Ioo 0 1) := by
    apply (integrable_const (1:ℝ)).mono' (by fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with x hx
    rw [Real.norm_of_nonneg (rpow_nonneg hx.1.le _)]
    exact rpow_le_one hx.1.le hx.2.le hv.le
  have hp : (∫ r in Ioo (0:ℝ) 1,r^v)=1/(v+1) := by
    rw [← integral_Ioc_eq_integral_Ioo,← intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1),
      integral_rpow (Or.inl (by linarith)),one_rpow,zero_rpow (by linarith : v+1≠0),sub_zero]
  cases right
  · have he : (fun x ↦ sideRadial false μ ρ x^v) =
        (fun x ↦ if x<μ then ((μ-x)/ρ)^v else 0) := by
      funext x
      by_cases hx : x<μ
      · simp [sideRadial,hx,max_eq_left (div_nonneg (sub_nonneg.mpr hx.le) hρ.le)]
      · simp [sideRadial,hx,max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (le_of_not_gt hx)) hρ.le),zero_rpow hv.ne']
    rw [he,GedUniformExperiment.integral_two_sides (m:=μ) hρ hρ _ _ hI (integrable_const _),hp]
    simp
    field_simp [hρ.ne',show v+1≠0 by linarith]
    ring
  · have he : (fun x ↦ sideRadial true μ ρ x^v) =
        (fun x ↦ if x<μ then 0 else ((x-μ)/ρ)^v) := by
      funext x
      by_cases hx : x<μ
      · simp [sideRadial,hx,max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hx.le) hρ.le),zero_rpow hv.ne']
      · simp [sideRadial,hx,max_eq_left (div_nonneg (sub_nonneg.mpr (le_of_not_gt hx)) hρ.le)]
    rw [he,GedUniformExperiment.integral_two_sides (m:=μ) hρ hρ _ _ (integrable_const _) hI,hp]
    simp
    field_simp [hρ.ne',show v+1≠0 by linarith]
    ring

noncomputable def sideSum (right : Bool) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ ρ : ℝ} (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (n : ℕ) (v : ℝ) (w : Ω) :=
  ∑ i∈Finset.range n,(sideRadial right μ ρ (sample.obs i w))^v

/-- First and second moment bound for the true radial power loss,
uniformly in the finite shape. -/
theorem sideSum_moments (right : Bool) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) {v : ℝ} (hv : 0<v) :
    MemLp (sideSum right sample n v) 2 P ∧
      (∫ w,sideSum right sample n v w ∂P)=(n:ℝ)/(2*(v+1)) ∧
      variance (sideSum right sample n v) P≤(n:ℝ)/(2*(v+1)) := by
  let _ := uniformLaw_probability (show μ-ρ<μ+ρ by linarith)
  let f (x : ℝ) := (sideRadial right μ ρ x)^v
  let X (i : ℕ) (w : Ω) := f (sample.obs i w)
  have hf : Measurable f := by unfold f sideRadial; fun_prop
  have hbound : ∀ᵐ x ∂uniformLaw (μ-ρ) (μ+ρ), ‖f x‖≤1 := by
    filter_upwards [uniform_support (μ:=μ) hρ] with x hx
    rw [Real.norm_of_nonneg (rpow_nonneg (side_nonneg right μ ρ x) _)]
    exact rpow_le_one (side_nonneg right μ ρ x) (side_le_one right hρ hx) hv.le
  have hLp : MemLp f 2 (uniformLaw (μ-ρ) (μ+ρ)) :=
    MemLp.of_bound hf.aestronglyMeasurable 1 hbound
  have hX (i : ℕ) : MemLp (X i) 2 P := (sample.law i).memLp_fun_comp hLp
  have hmean (i : ℕ) : (∫ w,X i w ∂P)=1/(2*(v+1)) :=
    ((sample.law i).integral_comp hf.aestronglyMeasurable).trans (side_integral right hρ hv)
  have hs (i : ℕ) : (∫ w,X i w^2 ∂P)≤1/(2*(v+1)) := by
    have he : (∫ w,X i w^2 ∂P)=∫ x,f x^2 ∂uniformLaw (μ-ρ) (μ+ρ) :=
      (sample.law i).integral_comp (hf.pow_const 2).aestronglyMeasurable
    rw [he]
    have hI := (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mp hLp
    have h := integral_mono_ae hI (hLp.integrable one_le_two) (by
      filter_upwards [uniform_support (μ:=μ) hρ] with x hx
      have h0 : 0≤f x := rpow_nonneg (side_nonneg right μ ρ x) _
      have h1 : f x≤1 := rpow_le_one (side_nonneg right μ ρ x) (side_le_one right hρ hx) hv.le
      nlinarith [mul_nonneg h0 (sub_nonneg.mpr h1)])
    exact h.trans_eq (side_integral right hρ hv)
  have hind : iIndepFun X P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he : sideSum right sample n v=∑ i∈Finset.range n,X i := by
    funext w
    simp [sideSum,X,f,Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i),?_,?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hmean,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _ ≤ ∑ i∈Finset.range n,1/(2*(v+1)) := by
        apply Finset.sum_le_sum
        intro i hi
        rw [variance_eq_sub (hX i)]
        exact (sub_le_self _ (sq_nonneg _)).trans (hs i)
      _ = _ := by simp [nsmul_eq_mul,div_eq_mul_inv]

/-- Lower-tail bound, on the scale of its mean rather than the
central-limit scale. -/
theorem sideSum_lower_tail (right : Bool) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {v : ℝ} (hv : 0<v) :
    P {w | sideSum right sample n v w < (n:ℝ)/(4*(v+1))}≤ENNReal.ofReal (8*(v+1)/n) := by
  obtain ⟨hL,hm,hV⟩ := sideSum_moments right hρ sample n hv
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hv' : 0<v+1 := by linarith
  let c := (n:ℝ)/(4*(v+1))
  have hc : 0<c := by dsimp [c]; positivity
  have h := meas_ge_le_variance_div_sq hL hc
  rw [hm] at h
  refine (measure_mono (t:={w | c≤|sideSum right sample n v w-(n:ℝ)/(2*(v+1))|}) ?_).trans
    (h.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro w hw
    have h1 : c<sideSum right sample n v w*(-1)+(n:ℝ)/(2*(v+1)) := by
      change sideSum right sample n v w<c at hw
      have he : (n:ℝ)/(2*(v+1))=2*c := by dsimp [c]; field_simp [hv'.ne'] <;> norm_num
      linarith
    exact h1.le.trans (by rw [show sideSum right sample n v w*(-1)+(n:ℝ)/(2*(v+1))=
      -(sideSum right sample n v w-(n:ℝ)/(2*(v+1))) by ring]; exact neg_le_abs _)
  · calc
      _ ≤ ((n:ℝ)/(2*(v+1)))/c^2 := div_le_div_of_nonneg_right hV (sq_nonneg _)
      _ = _ := by dsimp [c]; field_simp [hn'.ne',hv'.ne']; ring


/-- Geometric peeling gives a relative lower bound simultaneously
for every shape between one and n/B. Its failure probability is O(1/B),
uniformly over sample sizes. -/
theorem uniform_relative_lower (right : Bool) {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ ρ : ℝ} (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/B ∧
      sideSum right sample n v w < (n:ℝ)/(12*v)}≤ENNReal.ofReal (32/B) := by
  let vk (k : ℕ) := (n:ℝ)/(B*2^k)
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  let Bad (k : ℕ) : Set Ω := {w | 1≤vk k ∧
    sideSum right sample n (vk k) w < (n:ℝ)/(4*(vk k+1))}
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal (16/B)*(2⁻¹:ℝ≥0∞)^k := by
    by_cases h : 1≤vk k
    · have hsub : Bad k⊆{w | sideSum right sample n (vk k) w < (n:ℝ)/(4*(vk k+1))} :=
        fun w hw ↦ hw.2
      refine (measure_mono hsub).trans ((sideSum_lower_tail right hρ sample hn (by linarith : 0<vk k)).trans ?_)
      have hp : 0<(2:ℝ)^k := by positivity
      have he : 16/B*(2⁻¹:ℝ)^k=16/(B*2^k) := by rw [inv_pow]; field_simp [hB.ne',hp.ne']
      rw [show (2⁻¹:ℝ≥0∞)=ENNReal.ofReal ((2:ℝ)⁻¹) by rw [ENNReal.ofReal_inv_of_pos (by norm_num)]; norm_num,← ENNReal.ofReal_pow (by norm_num : (0:ℝ)≤2⁻¹),
        ← ENNReal.ofReal_mul (by positivity : 0≤16/B),he]
      apply ENNReal.ofReal_le_ofReal
      calc
        _ ≤ 16*vk k/n := div_le_div_of_nonneg_right (by linarith) hn'.le
        _ = _ := by dsimp [vk]; field_simp [hn'.ne',hB.ne',hp.ne']
    · have he : Bad k=∅ := by ext w; simp [Bad,h]
      simp [he]
  have hunion : P (⋃ k, Bad k)≤ENNReal.ofReal (32/B) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal (16/B)*(2⁻¹:ℝ≥0∞)^k := tsum_le_tsum hbad
    _ = _ := by
      rw [ENNReal.tsum_mul_left,ENNReal.tsum_geometric_two,
        ← ENNReal.ofReal_ofNat,← ENNReal.ofReal_mul (by positivity : 0≤16/B)]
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
  have hmono : sideSum right sample n (vk k) w≤sideSum right sample n v w := by
    unfold sideSum
    apply Finset.sum_le_sum
    intro i hi
    have hr := side_nonneg right μ ρ (sample.obs i w)
    have hh := side_le_one right hρ (hw i)
    by_cases hz : sideRadial right μ ρ (sample.obs i w)=0
    · simp [hz,zero_rpow hvp.ne',zero_rpow ((hvp.trans_le hkv).ne')]
    · exact rpow_le_rpow_of_exponent_ge (lt_of_le_of_ne hr (Ne.symm hz)) hh hkv
  apply mem_iUnion.mpr
  refine ⟨k,hv.trans hkv,?_⟩
  have hden : 4*(vk k+1)≤12*v := by linarith
  exact (hmono.trans_lt hS).trans_le (div_le_div_of_nonneg_left hn'.le (by linarith [hvp.trans_le hkv]) hden)




/-- On the side opposite a trial location, its power loss dominates
the true-center one-sided power loss. -/
theorem side_le_trial {μ ρ m x : ℝ} (hρ : 0<ρ) (right : Bool)
    (hm : if right then m≤μ else μ≤m) :
    sideRadial right μ ρ x≤|x-m|/ρ := by
  unfold sideRadial
  apply max_le _ (by positivity)
  cases right
  · simp at hm ⊢
    exact div_le_div_of_nonneg_right (by linarith [neg_abs_le (x-m)]) hρ.le
  · simp at hm ⊢
    exact div_le_div_of_nonneg_right (by linarith [le_abs_self (x-m)]) hρ.le

theorem sum_le_trial {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {μ ρ : ℝ} (hρ : 0<ρ) (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (n : ℕ) (w : Ω) {v : ℝ} (hv : 0≤v) (m : ℝ) (right : Bool)
    (hm : if right then m≤μ else μ≤m) :
    sideSum right sample n v w≤∑ i : Fin n,(|sample.obs i w-m|/ρ)^v := by
  unfold sideSum
  rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (|sample.obs i w-m|/ρ)^v) n]
  exact Finset.sum_le_sum fun i _ ↦ rpow_le_rpow (side_nonneg right μ ρ _) (side_le_trial hρ right hm) hv

theorem large_window_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {μ σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    ∃ V≥1, ∀ B>0, ∀ n : ℕ, 0<n →
      P {w | ∃ m v : ℝ, V≤v ∧ v≤(n:ℝ)/B ∧
        0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
          (n:ℝ)*log (2*(sqrt 3*σ))}≤ENNReal.ofReal (64/B) := by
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
    (hg.eventually (Iio_mem_nhds (show 0<C/24 by positivity)))
  obtain ⟨d,hd,hd'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (hw.eventually (Iio_mem_nhds (show eulerMascheroniConstant<eulerMascheroniConstant+1 by linarith)))
  let V := max 1 (max δ⁻¹ d⁻¹)
  refine ⟨V,le_max_left _ _,fun B hB n hn ↦ ?_⟩
  let Bad (right : Bool) := {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/B ∧
    sideSum right sample n v w < (n:ℝ)/(12*v)}
  have hprob : P (Bad false ∪ Bad true)≤ENNReal.ofReal (64/B) := by
    refine (measure_union_le _ _).trans ?_
    have h := add_le_add (uniform_relative_lower false hρ sample hn hB)
      (uniform_relative_lower true hρ sample hn hB)
    refine h.trans_eq ?_
    rw [← ENNReal.ofReal_add (by positivity) (by positivity)]
    congr 1
    ring
  refine (measure_mono (t:=Bad false ∪ Bad true) ?_).trans hprob
  rintro w ⟨m,v,hv,hvB,hcomp⟩
  have hv1 : 1≤v := (le_max_left _ _).trans hv
  have hvp : 0<v := zero_lt_one.trans_le hv1
  have hvt : v⁻¹∈Ioc (0:ℝ) δ := ⟨inv_pos.mpr hvp,by
    have hh := inv_anti₀ (inv_pos.mpr hδ) ((le_max_left δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using hh⟩
  have hvu : v⁻¹∈Ioc (0:ℝ) d := ⟨inv_pos.mpr hvp,by
    have hh := inv_anti₀ (inv_pos.mpr hd) ((le_max_right δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using hh⟩
  have hg' : gain v⁻¹/v⁻¹<C/24 := hδ' hvt
  have hw' : widthLog v⁻¹/v⁻¹<eulerMascheroniConstant+1 := hd' hvu
  rw [div_inv_eq_mul] at hg' hw'
  have hmul : C<exp (-(v*widthLog v⁻¹)) := by
    unfold C
    apply exp_lt_exp.mpr
    linarith only [hw',show widthLog v⁻¹*v=v*widthLog v⁻¹ by ring]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hgain : (n:ℝ)*gain v⁻¹<C*((n:ℝ)/(24*v)) := by
    have h := mul_lt_mul_of_pos_left hg' (div_pos hn' hvp)
    convert h using 1 <;> field_simp [hvp.ne']
  rw [held_contrast hvp hσ] at hcomp
  have hsum : (∑ i : Fin n,(|sample.obs i w-m|/ρ)^v)<(n:ℝ)/(12*v) := by
    by_contra! hS
    have hL := mul_lt_mul hmul hS (show 0<(n:ℝ)/(12*v) by positivity) (exp_pos _).le
    have hdiv : (n:ℝ)/(12*v)=2*((n:ℝ)/(24*v)) := by field_simp [hvp.ne'] <;> norm_num
    rw [hdiv] at hL
    have hpos : 0<C*((n:ℝ)/(24*v)) := by positivity
    change 0≤(n:ℝ)*gain v⁻¹-exp (-(v*widthLog v⁻¹))*(∑ i : Fin n,(|sample.obs i w-m|/ρ)^v) at hcomp
    nlinarith
  by_cases hm : m≤μ
  · exact Or.inr ⟨v,hv1,hvB,(sum_le_trial hρ sample n w hvp.le m true hm).trans_lt hsum⟩
  · exact Or.inl ⟨v,hv1,hvB,(sum_le_trial hρ sample n w hvp.le m false (le_of_not_ge hm)).trans_lt hsum⟩

end Asymptotics.Twopiece2MovingUniformPeel
