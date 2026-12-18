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

/-! # Uniform-truth peeling for the held and moving GED masks

One Chebyshev tail and one geometric peeling argument serve every radial
weight `g` with values in `[0,1]` on the uniform support: the two-sided
radial power (held mean) and the one-sided powers (moving mean), at the
coarse and fine peeling constants. -/

namespace Asymptotics.Twopiece2HeldUniformPeel
open Threshold

noncomputable def radial (μ ρ x : ℝ) := |x-μ|/ρ

theorem radial_nonneg {ρ : ℝ} (hρ : 0<ρ) (μ x : ℝ) : 0≤radial μ ρ x :=
  div_nonneg (abs_nonneg _) hρ.le

theorem radial_measurable {μ ρ : ℝ} : Measurable (radial μ ρ) := by unfold radial; fun_prop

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

end Asymptotics.Twopiece2HeldUniformPeel

namespace Asymptotics.Twopiece2MovingUniformPeel
open Threshold

noncomputable def sideRadial (right : Bool) (μ ρ x : ℝ) :=
  max (if right then (x-μ)/ρ else (μ-x)/ρ) 0

theorem side_nonneg (right : Bool) (μ ρ x : ℝ) : 0≤sideRadial right μ ρ x := le_max_right _ _

theorem side_measurable (right : Bool) (μ ρ : ℝ) :
    Measurable (fun x ↦ sideRadial right μ ρ x) := by unfold sideRadial; fun_prop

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

end Asymptotics.Twopiece2MovingUniformPeel

namespace Asymptotics.Twopiece2UniformPeel
open Threshold GedUniformHeldMoments
open Twopiece2HeldUniformPeel (uniform_support)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {μ ρ : ℝ}

/-- First and second moment bound for a radial power loss with weight in
`[0,1]` and per-observation mean `1/d`, uniformly in the finite shape. -/
theorem weight_moments {g : ℝ → ℝ} (hg : Measurable g) (hρ : 0<ρ) (h0 : ∀ x,0≤g x)
    (h1 : ∀ x∈Ioo (μ-ρ) (μ+ρ),g x≤1) (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    (n : ℕ) {v d : ℝ} (hv : 0≤v) (hint : (∫ x,g x^v ∂uniformLaw (μ-ρ) (μ+ρ))=1/d) :
    MemLp (fun w ↦ ∑ i∈Finset.range n,g (sample.obs i w)^v) 2 P ∧
      (∫ w,∑ i∈Finset.range n,g (sample.obs i w)^v ∂P)=(n:ℝ)/d ∧
      variance (fun w ↦ ∑ i∈Finset.range n,g (sample.obs i w)^v) P≤(n:ℝ)/d := by
  let _ := uniformLaw_probability (show μ-ρ<μ+ρ by linarith)
  let f (x : ℝ) := g x^v
  let X (i : ℕ) (w : Ω) := f (sample.obs i w)
  have hf : Measurable f := hg.pow_const v
  have hbound : ∀ᵐ x ∂uniformLaw (μ-ρ) (μ+ρ), ‖f x‖≤1 := by
    filter_upwards [uniform_support (μ:=μ) hρ] with x hx
    rw [Real.norm_of_nonneg (rpow_nonneg (h0 x) _)]
    exact rpow_le_one (h0 x) (h1 x hx) hv
  have hLp : MemLp f 2 (uniformLaw (μ-ρ) (μ+ρ)) :=
    MemLp.of_bound hf.aestronglyMeasurable 1 hbound
  have hX (i : ℕ) : MemLp (X i) 2 P := (sample.law i).memLp_fun_comp hLp
  have hmean (i : ℕ) : (∫ w,X i w ∂P)=1/d :=
    ((sample.law i).integral_comp hf.aestronglyMeasurable).trans hint
  have hs (i : ℕ) : (∫ w,X i w^2 ∂P)≤1/d := by
    have he : (∫ w,X i w^2 ∂P)=∫ x,f x^2 ∂uniformLaw (μ-ρ) (μ+ρ) :=
      (sample.law i).integral_comp (hf.pow_const 2).aestronglyMeasurable
    rw [he]
    have hI := (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mp hLp
    have h := integral_mono_ae hI (hLp.integrable one_le_two) (by
      filter_upwards [uniform_support (μ:=μ) hρ] with x hx
      have hf0 : 0≤f x := rpow_nonneg (h0 x) _
      have hf1 : f x≤1 := rpow_le_one (h0 x) (h1 x hx) hv
      nlinarith [mul_nonneg hf0 (sub_nonneg.mpr hf1)])
    exact h.trans_eq hint
  have hind : iIndepFun X P := sample.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he : (fun w ↦ ∑ i∈Finset.range n,g (sample.obs i w)^v)=∑ i∈Finset.range n,X i := by
    funext w
    simp [X,f,Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i),?_,?_⟩
  · rw [show (∑ i ∈ Finset.range n, X i) = fun w ↦ ∑ i ∈ Finset.range n, X i w from
        funext fun w ↦ Finset.sum_apply w _ _, integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hmean,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    ring
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hind.indepFun hij)]
    calc
      _ ≤ ∑ i∈Finset.range n,1/d := by
        apply Finset.sum_le_sum
        intro i hi
        rw [variance_eq_sub (hX i)]
        exact (sub_le_self _ (sq_nonneg _)).trans (hs i)
      _ = _ := by simp [nsmul_eq_mul,div_eq_mul_inv]

/-- Chebyshev lower tail at a fraction `θ` of the mean, on the scale of
the mean rather than the central-limit scale. -/
theorem weight_lower_tail {g : ℝ → ℝ} (hg : Measurable g) (hρ : 0<ρ) (h0 : ∀ x,0≤g x)
    (h1 : ∀ x∈Ioo (μ-ρ) (μ+ρ),g x≤1) (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    {n : ℕ} (hn : 0<n) {v d θ : ℝ} (hv : 0≤v) (hd : 0<d) (hθ : θ<1)
    (hint : (∫ x,g x^v ∂uniformLaw (μ-ρ) (μ+ρ))=1/d) :
    P {w | ∑ i∈Finset.range n,g (sample.obs i w)^v<θ*((n:ℝ)/d)}≤
      ENNReal.ofReal (d/((1-θ)^2*n)) := by
  obtain ⟨hL,hm,hV⟩ := weight_moments hg hρ h0 h1 sample n hv hint
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hθ' : 0<1-θ := by linarith
  have hc : 0<(1-θ)*((n:ℝ)/d) := mul_pos hθ' (div_pos hn' hd)
  have h := meas_ge_le_variance_div_sq hL hc
  rw [hm] at h
  refine (measure_mono (t:={w | (1-θ)*((n:ℝ)/d)≤
      |(∑ i∈Finset.range n,g (sample.obs i w)^v)-(n:ℝ)/d|}) ?_).trans
    (h.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro w hw
    change (∑ i∈Finset.range n,g (sample.obs i w)^v)<θ*((n:ℝ)/d) at hw
    change (1-θ)*((n:ℝ)/d)≤|(∑ i∈Finset.range n,g (sample.obs i w)^v)-(n:ℝ)/d|
    rw [abs_sub_comm,show (1-θ)*((n:ℝ)/d)=(n:ℝ)/d-θ*((n:ℝ)/d) by ring]
    exact (show (n:ℝ)/d-θ*((n:ℝ)/d)≤(n:ℝ)/d-∑ i∈Finset.range n,g (sample.obs i w)^v by
      linarith).trans (le_abs_self _)
  · calc
      _ ≤ ((n:ℝ)/d)/((1-θ)*((n:ℝ)/d))^2 := div_le_div_of_nonneg_right hV (sq_nonneg _)
      _ = _ := by field_simp [hn'.ne',hd.ne',hθ'.ne'] <;> ring

/-- Geometric peeling on the grid `n/(B q^k)`: a tail bound `c v/n`
for the threshold `T` at every grid shape at least `v0` gives the bound
`L` simultaneously for every shape between `v0` and `n/B`, provided `L`
at `v` is below `T` one grid step above. The failure probability is
O(1/B), uniformly over sample sizes. -/
theorem weight_relative_lower {g : ℝ → ℝ} (hρ : 0<ρ) (h0 : ∀ x,0≤g x)
    (h1 : ∀ x∈Ioo (μ-ρ) (μ+ρ),g x≤1) (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ)))
    {n : ℕ} (hn : 0<n) {B v0 q c : ℝ} (hB : 0<B) (hv0 : 0<v0) (hq : 1<q) (hc : 0≤c)
    (T L : ℝ → ℝ)
    (htail : ∀ v,v0≤v →
      P {w | ∑ i∈Finset.range n,g (sample.obs i w)^v<T v}≤ENNReal.ofReal (c*v/n))
    (hstep : ∀ v u,v0≤v → v≤u → u<q*v → L v≤T u) :
    P {w | ∃ v : ℝ, v0≤v ∧ v≤(n:ℝ)/B ∧ ∑ i∈Finset.range n,g (sample.obs i w)^v<L v}≤
      ENNReal.ofReal (c/B*(1-q⁻¹)⁻¹) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hq0 : 0<q := by linarith
  have hqi : q⁻¹<1 := (inv_lt_one₀ hq0).mpr hq
  let vk (k : ℕ) := (n:ℝ)/(B*q^k)
  let Bad (k : ℕ) : Set Ω := {w | v0≤vk k ∧
    ∑ i∈Finset.range n,g (sample.obs i w)^(vk k)<T (vk k)}
  have hbad (k : ℕ) : P (Bad k)≤ENNReal.ofReal (c/B*q⁻¹^k) := by
    by_cases h : v0≤vk k
    · have hsub : Bad k⊆{w | ∑ i∈Finset.range n,g (sample.obs i w)^(vk k)<T (vk k)} :=
        fun w hw ↦ hw.2
      refine (measure_mono hsub).trans ((htail (vk k) h).trans
        (ENNReal.ofReal_le_ofReal (le_of_eq ?_)))
      have hp : 0<q^k := by positivity
      dsimp [vk]
      rw [inv_pow]
      field_simp [hn'.ne',hB.ne',hp.ne'] <;> ring
    · have he : Bad k=∅ := by ext w; simp [Bad,h]
      simp [he]
  have hs : Summable (fun k : ℕ ↦ c/B*q⁻¹^k) :=
    (summable_geometric_of_lt_one (inv_nonneg.mpr hq0.le) hqi).mul_left _
  have hunion : P (⋃ k,Bad k)≤ENNReal.ofReal (c/B*(1-q⁻¹)⁻¹) := calc
    _ ≤ ∑' k,P (Bad k) := measure_iUnion_le _
    _ ≤ ∑' k,ENNReal.ofReal (c/B*q⁻¹^k) := ENNReal.tsum_le_tsum hbad
    _ = _ := by
      rw [← ENNReal.ofReal_tsum_of_nonneg (fun k ↦ by positivity) hs,
        tsum_mul_left,tsum_geometric_of_lt_one (inv_nonneg.mpr hq0.le) hqi]
  refine (measure_mono_ae ?_).trans hunion
  have hobs (i : ℕ) : ∀ᵐ w ∂P, sample.obs i w∈Ioo (μ-ρ) (μ+ρ) :=
    ((sample.law i).ae_iff (measurableSet_Ioo.mem : Measurable (fun x : ℝ ↦ x∈Ioo (μ-ρ) (μ+ρ)))).mpr
      (uniform_support hρ)
  filter_upwards [ae_all_iff.mpr hobs] with w hw
  rintro ⟨v,hv,hv',hS⟩
  have hvp : 0<v := hv0.trans_le hv
  have hratio : 1≤(n:ℝ)/(B*v) := (le_div_iff₀ (mul_pos hB hvp)).2 (by
    have h := (le_div_iff₀ hB).mp hv'
    nlinarith)
  obtain ⟨k,hk,hk'⟩ := exists_nat_pow_near hratio hq
  have hpow : 0<q^k := by positivity
  have hkv : v≤vk k := by
    dsimp [vk]
    apply (le_div_iff₀ (mul_pos hB hpow)).2
    have hh := (le_div_iff₀ (mul_pos hB hvp)).mp hk
    nlinarith only [hh]
  have hkv' : vk k<q*v := by
    dsimp [vk]
    apply (div_lt_iff₀ (mul_pos hB hpow)).2
    have hh := (div_lt_iff₀ (mul_pos hB hvp)).mp hk'
    rw [pow_succ] at hh
    nlinarith only [hh]
  have hmono : ∑ i∈Finset.range n,g (sample.obs i w)^(vk k)≤
      ∑ i∈Finset.range n,g (sample.obs i w)^v := by
    apply Finset.sum_le_sum
    intro i hi
    by_cases hz : g (sample.obs i w)=0
    · simp [hz,zero_rpow hvp.ne',zero_rpow ((hvp.trans_le hkv).ne')]
    · exact rpow_le_rpow_of_exponent_ge (lt_of_le_of_ne (h0 _) (Ne.symm hz)) (h1 _ (hw i)) hkv
  apply mem_iUnion.mpr
  refine ⟨k,hv.trans hkv,?_⟩
  exact (hmono.trans_lt hS).trans_le (hstep v (vk k) hv hkv hkv')

theorem gain_ratio : Tendsto (fun t : ℝ ↦ gain t/t) (𝓝[>] 0) (𝓝 0) := by
  simpa [gain_zero,smul_eq_mul,div_eq_mul_inv,mul_comm] using gain_derivative.tendsto_slope_zero_right

theorem width_ratio : Tendsto (fun t : ℝ ↦ widthLog t/t) (𝓝[>] 0)
    (𝓝 eulerMascheroniConstant) := by
  have h : widthLog 0=0 := by simp [widthLog]
  simpa [h,smul_eq_mul,div_eq_mul_inv,mul_comm] using widthLog_derivative.tendsto_slope_zero_right

/-- Deterministic large-shape bound with SD held and any trial location:
a fit at least as competitive as the uniform trace has radial power sum
below `n/(c v)` once the shape exceeds a threshold depending on `c`. -/
theorem competitive_power_small {σ c : ℝ} (hσ : 0<σ) (hc : 0<c) :
    ∃ V≥1, ∀ (n : ℕ) (x : Fin n → ℝ) (m v : ℝ), 0<n → V≤v →
      0≤UnivariateML.Ged.logLik v x (m,σ)+(n:ℝ)*log (2*(sqrt 3*σ)) →
      (∑ i,(|x i-m|/(sqrt 3*σ))^v)<(n:ℝ)/(c*v) := by
  let C := exp (-(eulerMascheroniConstant+1))
  have hC : 0<C := exp_pos _
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (gain_ratio.eventually (Iio_mem_nhds (show 0<C/(2*c) by positivity)))
  obtain ⟨d,hd,hd'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (width_ratio.eventually (Iio_mem_nhds (show eulerMascheroniConstant<eulerMascheroniConstant+1 by linarith)))
  refine ⟨max 1 (max δ⁻¹ d⁻¹),le_max_left _ _,fun n x m v hn hv hcomp ↦ ?_⟩
  have hv1 : 1≤v := (le_max_left _ _).trans hv
  have hvp : 0<v := zero_lt_one.trans_le hv1
  have hvt : v⁻¹∈Ioc (0:ℝ) δ := ⟨inv_pos.mpr hvp,by
    have hh := inv_anti₀ (inv_pos.mpr hδ) ((le_max_left δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using hh⟩
  have hvu : v⁻¹∈Ioc (0:ℝ) d := ⟨inv_pos.mpr hvp,by
    have hh := inv_anti₀ (inv_pos.mpr hd) ((le_max_right δ⁻¹ d⁻¹).trans ((le_max_right 1 _).trans hv))
    simpa using hh⟩
  have hg' : gain v⁻¹/v⁻¹<C/(2*c) := hδ' hvt
  have hw' : widthLog v⁻¹/v⁻¹<eulerMascheroniConstant+1 := hd' hvu
  rw [div_inv_eq_mul] at hg' hw'
  have hmul : C<exp (-(v*widthLog v⁻¹)) := by
    unfold C
    apply exp_lt_exp.mpr
    linarith only [hw',show widthLog v⁻¹*v=v*widthLog v⁻¹ by ring]
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hgain : (n:ℝ)*gain v⁻¹<C*((n:ℝ)/(2*c*v)) := by
    have h := mul_lt_mul_of_pos_left hg' (div_pos hn' hvp)
    convert h using 1 <;> field_simp [hvp.ne',hc.ne'] <;> ring
  rw [held_contrast hvp hσ] at hcomp
  by_contra! hS
  have hL := mul_lt_mul hmul hS (show 0<(n:ℝ)/(c*v) by positivity) (exp_pos _).le
  have hdiv : (n:ℝ)/(c*v)=2*((n:ℝ)/(2*c*v)) := by
    field_simp [hvp.ne',hc.ne'] <;> ring
  rw [hdiv] at hL
  have hpos : 0<C*((n:ℝ)/(2*c*v)) := by positivity
  nlinarith

end Asymptotics.Twopiece2UniformPeel

namespace Asymptotics.Twopiece2HeldUniformPeel
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {μ ρ : ℝ}

/-- First and second moment bound for the true radial power loss,
uniformly in the finite shape. -/
theorem powerSum_moments (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) {v : ℝ} (hv : 0≤v) :
    MemLp (powerSum sample n v) 2 P ∧
      (∫ w,powerSum sample n v w ∂P)=(n:ℝ)/(v+1) ∧
      variance (powerSum sample n v) P≤(n:ℝ)/(v+1) :=
  Twopiece2UniformPeel.weight_moments radial_measurable hρ (radial_nonneg hρ μ)
    (fun _ hx ↦ radial_le_one hρ hx) sample n hv (radial_power_integral hρ hv)

/-- Lower-tail bound, on the scale of its mean rather than the
central-limit scale. -/
theorem powerSum_lower_tail (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {v : ℝ} (hv : 0≤v) :
    P {w | powerSum sample n v w < (n:ℝ)/(2*(v+1))}≤ENNReal.ofReal (4*(v+1)/n) := by
  rw [show (n:ℝ)/(2*(v+1))=1/2*((n:ℝ)/(v+1)) by
      rw [show (2:ℝ)*(v+1)=(v+1)*2 by ring, ← div_div]; ring,
    show 4*(v+1)/(n:ℝ)=(v+1)/((1-1/2)^2*n) by ring]
  exact Twopiece2UniformPeel.weight_lower_tail (θ:=1/2) radial_measurable hρ (radial_nonneg hρ μ)
    (fun _ hx ↦ radial_le_one hρ hx) sample hn hv (by linarith) (by norm_num)
    (radial_power_integral hρ hv)

/-- Geometric peeling gives a relative lower bound simultaneously
for every shape between one and n/B. Its failure probability is O(1/B),
uniformly over sample sizes. -/
theorem uniform_relative_lower (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/B ∧
      powerSum sample n v w < (n:ℝ)/(6*v)}≤ENNReal.ofReal (16/B) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  rw [show (16:ℝ)/B=8/B*(1-(2:ℝ)⁻¹)⁻¹ by rw [show (1-(2:ℝ)⁻¹)⁻¹=2 by norm_num]; ring]
  refine Twopiece2UniformPeel.weight_relative_lower (v0:=1) (q:=2) (c:=8) hρ (radial_nonneg hρ μ)
    (fun _ hx ↦ radial_le_one hρ hx) sample hn hB one_pos (by norm_num) (by norm_num)
    (fun v ↦ (n:ℝ)/(2*(v+1))) (fun v ↦ (n:ℝ)/(6*v))
    (fun v hv ↦ (powerSum_lower_tail hρ sample hn (by linarith)).trans
      (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (by linarith) hn'.le))) ?_
  intro v u hv hvu hu
  show (n:ℝ)/(6*v)≤(n:ℝ)/(2*(u+1))
  exact div_le_div_of_nonneg_left hn'.le (by linarith) (by linarith)

/-- Uniform exclusion of the part of the small-inverse-shape region
where n/df is large. The bound applies to actual competitive fits,
not just to a fixed local likelihood path. -/
theorem large_window_probability {σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    ∃ V≥1, ∀ B>0, ∀ n : ℕ, 0<n →
      P {w | ∃ v : ℝ, V≤v ∧ v≤(n:ℝ)/B ∧
        0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (μ,σ)+
          (n:ℝ)*log (2*(sqrt 3*σ))}≤ENNReal.ofReal (16/B) := by
  have hρ : 0<sqrt 3*σ := by positivity
  obtain ⟨V,hV,hsmall⟩ := Twopiece2UniformPeel.competitive_power_small hσ (show (0:ℝ)<6 by norm_num)
  refine ⟨V,hV,fun B hB n hn ↦ ?_⟩
  refine (measure_mono ?_).trans (uniform_relative_lower hρ sample hn hB)
  rintro w ⟨v,hv,hvB,hcomp⟩
  refine ⟨v,le_trans hV hv,hvB,?_⟩
  have hEq : (∑ i : Fin n,(|sample.obs i w-μ|/(sqrt 3*σ))^v)=powerSum sample n v w := by
    unfold powerSum radial
    exact Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (|sample.obs i w-μ|/(sqrt 3*σ))^v) n
  rw [← hEq]
  exact hsmall n _ μ v hn hv hcomp

end Asymptotics.Twopiece2HeldUniformPeel

namespace Asymptotics.Twopiece2MovingUniformPeel
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {μ ρ : ℝ}

/-- First and second moment bound for the true one-sided power loss,
uniformly in the finite shape. -/
theorem sideSum_moments (right : Bool) (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) (n : ℕ) {v : ℝ} (hv : 0<v) :
    MemLp (sideSum right sample n v) 2 P ∧
      (∫ w,sideSum right sample n v w ∂P)=(n:ℝ)/(2*(v+1)) ∧
      variance (sideSum right sample n v) P≤(n:ℝ)/(2*(v+1)) :=
  Twopiece2UniformPeel.weight_moments (side_measurable right μ ρ) hρ (side_nonneg right μ ρ)
    (fun _ hx ↦ side_le_one right hρ hx) sample n hv.le (side_integral right hρ hv)

/-- Lower-tail bound, on the scale of its mean rather than the
central-limit scale. -/
theorem sideSum_lower_tail (right : Bool) (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {v : ℝ} (hv : 0<v) :
    P {w | sideSum right sample n v w < (n:ℝ)/(4*(v+1))}≤ENNReal.ofReal (8*(v+1)/n) := by
  rw [show (n:ℝ)/(4*(v+1))=1/2*((n:ℝ)/(2*(v+1))) by
      rw [show (4:ℝ)*(v+1)=2*(v+1)*2 by ring, ← div_div]; ring,
    show 8*(v+1)/(n:ℝ)=2*(v+1)/((1-1/2)^2*n) by ring]
  exact Twopiece2UniformPeel.weight_lower_tail (θ:=1/2) (side_measurable right μ ρ) hρ
    (side_nonneg right μ ρ) (fun _ hx ↦ side_le_one right hρ hx) sample hn hv.le (by linarith)
    (by norm_num) (side_integral right hρ hv)

/-- Geometric peeling gives a relative lower bound simultaneously
for every shape between one and n/B. Its failure probability is O(1/B),
uniformly over sample sizes. -/
theorem uniform_relative_lower (right : Bool) (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 1≤v ∧ v≤(n:ℝ)/B ∧
      sideSum right sample n v w < (n:ℝ)/(12*v)}≤ENNReal.ofReal (32/B) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  rw [show (32:ℝ)/B=16/B*(1-(2:ℝ)⁻¹)⁻¹ by rw [show (1-(2:ℝ)⁻¹)⁻¹=2 by norm_num]; ring]
  refine Twopiece2UniformPeel.weight_relative_lower (v0:=1) (q:=2) (c:=16) hρ
    (side_nonneg right μ ρ) (fun _ hx ↦ side_le_one right hρ hx) sample hn hB one_pos
    (by norm_num) (by norm_num) (fun v ↦ (n:ℝ)/(4*(v+1))) (fun v ↦ (n:ℝ)/(12*v))
    (fun v hv ↦ (sideSum_lower_tail right hρ sample hn (by linarith)).trans
      (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (by linarith) hn'.le))) ?_
  intro v u hv hvu hu
  show (n:ℝ)/(12*v)≤(n:ℝ)/(4*(u+1))
  exact div_le_div_of_nonneg_left hn'.le (by linarith) (by linarith)

theorem large_window_probability {σ : ℝ} (hσ : 0<σ)
    (sample : IIDSample P (uniformLaw (μ-sqrt 3*σ) (μ+sqrt 3*σ))) :
    ∃ V≥1, ∀ B>0, ∀ n : ℕ, 0<n →
      P {w | ∃ m v : ℝ, V≤v ∧ v≤(n:ℝ)/B ∧
        0≤UnivariateML.Ged.logLik v (fun i : Fin n ↦ sample.obs i w) (m,σ)+
          (n:ℝ)*log (2*(sqrt 3*σ))}≤ENNReal.ofReal (64/B) := by
  have hρ : 0<sqrt 3*σ := by positivity
  obtain ⟨V,hV,hsmall⟩ := Twopiece2UniformPeel.competitive_power_small hσ (show (0:ℝ)<12 by norm_num)
  refine ⟨V,hV,fun B hB n hn ↦ ?_⟩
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
  have hv1 : 1≤v := le_trans hV hv
  have hsum := hsmall n _ m v hn hv hcomp
  by_cases hm : m≤μ
  · exact Or.inr ⟨v,hv1,hvB,(sum_le_trial hρ sample n w (zero_le_one.trans hv1) m true hm).trans_lt hsum⟩
  · exact Or.inl ⟨v,hv1,hvB,
      (sum_le_trial hρ sample n w (zero_le_one.trans hv1) m false (le_of_not_ge hm)).trans_lt hsum⟩

end Asymptotics.Twopiece2MovingUniformPeel

namespace Asymptotics.Twopiece3FreeUniformPeel
open Threshold Twopiece2HeldUniformPeel

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {μ ρ : ℝ}

theorem fine_lower_tail (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {v : ℝ} (hv : 0≤v) :
    P {w | powerSum sample n v w < 9/10*((n:ℝ)/(v+1))}≤ENNReal.ofReal (100*(v+1)/n) := by
  rw [show 100*(v+1)/(n:ℝ)=(v+1)/((1-9/10)^2*n) by ring]
  exact Twopiece2UniformPeel.weight_lower_tail (θ:=9/10) radial_measurable hρ (radial_nonneg hρ μ)
    (fun _ hx ↦ radial_le_one hρ hx) sample hn hv (by linarith) (by norm_num)
    (radial_power_integral hρ hv)

/-- Geometric peeling gives a relative lower bound simultaneously
for every shape between twenty and n/B. Its failure probability is O(1/B),
uniformly over sample sizes. -/
theorem fine_relative_lower (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 20≤v ∧ v≤(n:ℝ)/B ∧
      powerSum sample n v w < 3/4*((n:ℝ)/v)}≤ENNReal.ofReal (2000/B) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  rw [show (2000:ℝ)/B=200/B*(1-(10/9:ℝ)⁻¹)⁻¹ by rw [show (1-(10/9:ℝ)⁻¹)⁻¹=10 by norm_num]; ring]
  refine Twopiece2UniformPeel.weight_relative_lower (v0:=20) (q:=10/9) (c:=200) hρ
    (radial_nonneg hρ μ) (fun _ hx ↦ radial_le_one hρ hx) sample hn hB (by norm_num)
    (by norm_num) (by norm_num) (fun v ↦ 9/10*((n:ℝ)/(v+1))) (fun v ↦ 3/4*((n:ℝ)/v))
    (fun v hv ↦ (fine_lower_tail hρ sample hn (by linarith)).trans
      (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (by linarith) hn'.le))) ?_
  intro v u hv hvu hu
  show 3/4*((n:ℝ)/v)≤9/10*((n:ℝ)/(u+1))
  have hvp : 0<v := by linarith
  have h := div_le_div_of_nonneg_left hn'.le (by linarith : 0<u+1) (by linarith : u+1≤(6/5)*v)
  have he : 9/10*((n:ℝ)/((6/5)*v))=3/4*((n:ℝ)/v) := by field_simp [hvp.ne']; ring
  rw [← he]
  exact mul_le_mul_of_nonneg_left h (by norm_num)

end Asymptotics.Twopiece3FreeUniformPeel

namespace Asymptotics.Twopiece3FreeUniformSidePeel
open Threshold Twopiece2MovingUniformPeel

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {μ ρ : ℝ}

theorem fine_lower_tail (right : Bool) (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {v : ℝ} (hv : 0<v) :
    P {w | sideSum right sample n v w < 19/20*((n:ℝ)/(2*(v+1)))}≤ENNReal.ofReal (800*(v+1)/n) := by
  rw [show 800*(v+1)/(n:ℝ)=2*(v+1)/((1-19/20)^2*n) by ring]
  exact Twopiece2UniformPeel.weight_lower_tail (θ:=19/20) (side_measurable right μ ρ) hρ
    (side_nonneg right μ ρ) (fun _ hx ↦ side_le_one right hρ hx) sample hn hv.le (by linarith)
    (by norm_num) (side_integral right hρ hv)

/-- Geometric peeling gives a relative lower bound simultaneously
for every shape between twenty and n/B. Its failure probability is O(1/B),
uniformly over sample sizes. -/
theorem fine_relative_lower (right : Bool) (hρ : 0<ρ)
    (sample : IIDSample P (uniformLaw (μ-ρ) (μ+ρ))) {n : ℕ} (hn : 0<n)
    {B : ℝ} (hB : 0<B) :
    P {w | ∃ v : ℝ, 20≤v ∧ v≤(n:ℝ)/B ∧
      sideSum right sample n v w < 21/50*((n:ℝ)/v)}≤ENNReal.ofReal (32000/B) := by
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  rw [show (32000:ℝ)/B=1600/B*(1-(20/19:ℝ)⁻¹)⁻¹ by
    rw [show (1-(20/19:ℝ)⁻¹)⁻¹=20 by norm_num]; ring]
  refine Twopiece2UniformPeel.weight_relative_lower (v0:=20) (q:=20/19) (c:=1600) hρ
    (side_nonneg right μ ρ) (fun _ hx ↦ side_le_one right hρ hx) sample hn hB (by norm_num)
    (by norm_num) (by norm_num) (fun v ↦ 19/20*((n:ℝ)/(2*(v+1)))) (fun v ↦ 21/50*((n:ℝ)/v))
    (fun v hv ↦ (fine_lower_tail right hρ sample hn (by linarith)).trans
      (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (by linarith) hn'.le))) ?_
  intro v u hv hvu hu
  show 21/50*((n:ℝ)/v)≤19/20*((n:ℝ)/(2*(u+1)))
  have hvp : 0<v := by linarith
  have he : 21/50*((n:ℝ)/v)≤19/20*(((n:ℝ)/v)/(9/4)) := by
    nlinarith only [div_nonneg hn'.le hvp.le]
  have hf : ((n:ℝ)/v)/(9/4)=(n:ℝ)/(2*((9/8)*v)) := by ring
  rw [hf] at he
  apply he.trans
  apply mul_le_mul_of_nonneg_left _ (by norm_num)
  exact div_le_div_of_nonneg_left hn'.le (by linarith) (by linarith)

end Asymptotics.Twopiece3FreeUniformSidePeel
