module

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
public import Asymptotics.Basic.Limit
import all Asymptotics.Edge.General
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportEdge

theorem cdf_integral {f : ℝ → ℝ} (hm : Measurable f) (hn : ∀ x, 0≤f x)
    (hz : ∀ x≤0, f x=0) {d : ℝ} (hd : 0<d) :
    (volume.withDensity (fun x ↦ ENNReal.ofReal (f x))).real (Iic d) =
      ∫ x in (0:ℝ)..d, f x := by
  rw [Measure.real,withDensity_apply _ measurableSet_Iic,
    ← lintegral_indicator measurableSet_Iic,intervalIntegral.integral_of_le hd.le]
  have he : (Iic d).indicator (fun x ↦ ENNReal.ofReal (f x)) =
      (Ioc 0 d).indicator (fun x ↦ ENNReal.ofReal (f x)) := by
    funext x
    by_cases hx : 0<x
    · by_cases ht : x≤d <;> simp [Set.mem_Ioc,Set.mem_Iic,hx,ht]
    · simp [Set.mem_Ioc,hx,hz x (le_of_not_gt hx)]
  rw [he,lintegral_indicator measurableSet_Ioc,
    integral_eq_lintegral_of_nonneg_ae (ae_of_all _ hn) hm.aestronglyMeasurable]

theorem tail_ratio {ν : Measure ℝ} {f : ℝ → ℝ} {a C : ℝ}
    (ha : 0<a) (hC : 0<C) (hint : Integrable f)
    (hcdf : ∀ d>0, ν.real (Iic d)=∫ x in (0:ℝ)..d, f x)
    (hratio : Tendsto (fun d : ℝ ↦ f d/(C*d^(a-1))) (𝓝[>] 0) (𝓝 1)) :
    Tendsto (fun d : ℝ ↦ ν.real (Iic d)/d^a) (𝓝[>] 0) (𝓝 (C/a)) := by
  have bound (k : ℝ) (d : ℝ) (hd : 0<d) :
      (∫ x in (0:ℝ)..d, k*C*x^(a-1))=k*C*(d^a/a) := by
    rw [intervalIntegral.integral_const_mul,integral_rpow (Or.inl (by linarith : -1<a-1)),
      sub_add_cancel,Real.zero_rpow ha.ne',sub_zero]
  have hpow (k d : ℝ) : IntervalIntegrable (fun x : ℝ ↦ k*C*x^(a-1)) volume 0 d :=
    (intervalIntegral.intervalIntegrable_rpow' (by linarith : -1<a-1)).const_mul _
  rw [tendsto_order]
  constructor
  · intro l hl
    have hk : l*a/C<1 := (div_lt_iff₀ hC).mpr (by
      have hh := (lt_div_iff₀ ha).mp hl
      linarith)
    obtain ⟨k,hk₁,hk₂⟩ := exists_between hk
    have he := (tendsto_order.mp hratio).1 k hk₂
    obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp he
    filter_upwards [Ioc_mem_nhdsGT hδ] with d hd
    rw [hcdf d hd.1]
    have hm := intervalIntegral.integral_mono_on_of_le_Ioo hd.1.le (hpow k d)
      hint.intervalIntegrable (fun x hx ↦ by
        have hh := hδ' (show x∈Ioc 0 δ from ⟨hx.1,hx.2.le.trans hd.2⟩)
        simpa only [mul_assoc] using ((lt_div_iff₀ (mul_pos hC (Real.rpow_pos_of_pos hx.1 _))).mp hh).le)
    rw [bound k d hd.1] at hm
    apply (lt_div_iff₀ (Real.rpow_pos_of_pos hd.1 a)).mpr
    apply lt_of_lt_of_le _ hm
    have hh := (div_lt_iff₀ hC).mp hk₁
    have hh' : l<k*C/a := (lt_div_iff₀ ha).mpr hh
    calc
      l*d^a < (k*C/a)*d^a := mul_lt_mul_of_pos_right hh' (Real.rpow_pos_of_pos hd.1 a)
      _ = k*C*(d^a/a) := by ring
  · intro u hu
    have hk : 1<u*a/C := (lt_div_iff₀ hC).mpr (by
      have hh := (div_lt_iff₀ ha).mp hu
      linarith)
    obtain ⟨k,hk₁,hk₂⟩ := exists_between hk
    have he := (tendsto_order.mp hratio).2 k hk₁
    obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp he
    filter_upwards [Ioc_mem_nhdsGT hδ] with d hd
    rw [hcdf d hd.1]
    have hm := intervalIntegral.integral_mono_on_of_le_Ioo hd.1.le
      hint.intervalIntegrable (hpow k d) (fun x hx ↦ by
        have hh := hδ' (show x∈Ioc 0 δ from ⟨hx.1,hx.2.le.trans hd.2⟩)
        have hh' := (div_lt_iff₀ (mul_pos hC (Real.rpow_pos_of_pos hx.1 _))).mp hh
        simpa only [mul_assoc] using hh'.le)
    rw [bound k d hd.1] at hm
    apply (div_lt_iff₀ (Real.rpow_pos_of_pos hd.1 a)).mpr
    apply lt_of_le_of_lt hm
    have hh := (lt_div_iff₀ hC).mp hk₂
    have hh' : k*C/a<u := (div_lt_iff₀ ha).mpr hh
    calc
      k*C*(d^a/a) = (k*C/a)*d^a := by ring
      _ < u*d^a := mul_lt_mul_of_pos_right hh' (Real.rpow_pos_of_pos hd.1 a)


theorem edge_of_density {f : ℝ → ℝ} {a C : ℝ} (ha : 0<a) (hC : 0<C)
    (hm : Measurable f) (hn : ∀ x, 0≤f x) (hz : ∀ x≤0, f x=0)
    (hprob : IsProbabilityMeasure (volume.withDensity (fun x ↦ ENNReal.ofReal (f x))))
    (hratio : Tendsto (fun d : ℝ ↦ f d/(C*d^(a-1))) (𝓝[>] 0) (𝓝 1)) :
    Edge.EdgeLaw (volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) (C/a) a ∧
    Edge.EdgeDensity (volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) (C/a) a f := by
  have hi := hprob.measure_univ
  rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ] at hi
  have hint : Integrable f := (lintegral_ofReal_ne_top_iff_integrable
    hm.aestronglyMeasurable (ae_of_all _ hn)).mp (by rw [hi]; simp)
  refine ⟨⟨ha,div_pos hC ha,?_,tail_ratio ha hC hint (fun d hd ↦ cdf_integral hm hn hz hd) hratio⟩,
    hm,hn,⟨1,one_pos,restrict_withDensity measurableSet_Ioc _⟩,?_⟩
  · rw [ae_withDensity_iff hm.ennreal_ofReal]
    exact ae_of_all _ fun x hx ↦ by
      by_contra h
      exact hx (by rw [hz x (le_of_not_gt h),ENNReal.ofReal_zero])
  · rw [div_mul_cancel₀ _ ha.ne']
    exact hratio

/-- Density blowup is strictly subunit; at the unit edge the
one-sided density limit is finite and positive. -/
theorem spike {f : ℝ → ℝ} {C a : ℝ} (hC : 0<C) (ha : a<1)
    (h : Tendsto (fun d : ℝ ↦ f d/(C*d^(a-1))) (𝓝[>] 0) (𝓝 1)) :
    Tendsto f (𝓝[>] 0) atTop := by
  have hp := (tendsto_rpow_neg_nhdsGT_zero (show a-1<0 by linarith)).const_mul_atTop hC
  apply (hp.atTop_mul_pos zero_lt_one h).congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with d hd
  rw [mul_div_cancel₀ _ (mul_pos hC (Real.rpow_pos_of_pos hd _)).ne']

theorem unit_limit {f : ℝ → ℝ} {C : ℝ} (hC : 0<C)
    (h : Tendsto (fun d : ℝ ↦ f d/(C*d^((1:ℝ)-1))) (𝓝[>] 0) (𝓝 1)) :
    Tendsto f (𝓝[>] 0) (𝓝 C) := by
  have hl := h.const_mul C
  rw [mul_one] at hl
  apply hl.congr'
  filter_upwards with d
  simp only [sub_self,Real.rpow_zero,mul_one,mul_div_cancel₀ _ hC.ne']

/-- Actual extreme-statistic limit, at all positive exponents. -/
theorem minimum_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c a : ℝ} (he : Edge.EdgeLaw ν c a) (sample : IIDSample P ν) :
    let := Threshold.weibullExtremeLaw_probability (α:=a) he.coefficient_pos
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)^a⁻¹*(Threshold.sampleMin sample n w))
      atTop id (fun _ ↦ P) (Threshold.weibullExtremeLaw c a) := by
  have h : Tendsto (fun d : ℝ ↦ cdf ν (0+d)/d^a) (𝓝[>] 0) (𝓝 c) := by
    simpa only [zero_add,cdf_eq_real] using he.tail
  simpa only [sub_zero] using Threshold.lower_endpoint_power_limit sample
    he.coefficient_pos he.exponent_pos h

/-- A strictly increasing coordinate on the positive-likelihood interval
precludes an interior local maximum, irrespective of the other held/free
coordinates. -/
theorem not_local_max_of_strictMono {f : ℝ → ℝ} {m t : ℝ}
    (h : StrictMonoOn f (Iio m)) (ht : t<m) :
    ¬ IsLocalMax f t := by
  intro hmax
  have he : ∀ᶠ u in 𝓝 t, f u≤f t := hmax
  have he' : ∀ᶠ u in 𝓝[>] t, f u≤f t :=
    he.filter_mono nhdsWithin_le_nhds
  have hm : ∀ᶠ u in 𝓝[>] t, u<m :=
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds ht)
  have hd : ∀ᶠ u in 𝓝[>] t, t<u := self_mem_nhdsWithin
  obtain ⟨u,hu,hum,hut⟩ := (he'.and (hm.and hd)).exists
  exact (h ht hum hut).not_ge hu

/-- A strictly improving endpoint slice rules out a local maximum of
the entire criterion, even when other coordinates are free. -/
theorem not_joint_local_max {E : Type*} [TopologicalSpace E]
    {f : ℝ × E → ℝ} {m t : ℝ} {z : E}
    (h : StrictMonoOn (fun u ↦ f (u,z)) (Iio m)) (ht : t<m) :
    ¬ IsLocalMax f (t,z) := by
  intro hm
  apply not_local_max_of_strictMono h ht
  have hc : Tendsto (fun u : ℝ ↦ (u,z)) (𝓝 t) (𝓝 (t,z)) :=
    (continuous_id.prodMk continuous_const).continuousAt
  exact hc.eventually hm

theorem product_strictMono {n : ℕ} (hn : 0<n) {f : Fin n → ℝ → ℝ}
    {m : ℝ} (h : ∀ i, StrictMonoOn (f i) (Iio m))
    (hp : ∀ i t, t<m → 0<f i t) :
    StrictMonoOn (fun t ↦ ∏ i, f i t) (Iio m) := by
  intro t ht u hu htu
  exact Finset.prod_lt_prod_of_nonempty₀
    (fun i _ ↦ hp i t ht) (fun i _ ↦ h i ht hu htu)
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩

theorem product_spike {n : ℕ} {f : Fin n → ℝ → ℝ} {m : ℝ} (j : Fin n)
    (h : ∀ i, StrictMonoOn (f i) (Iio m))
    (hp : ∀ i t, t<m → 0<f i t)
    (hs : Tendsto (fun d : ℝ ↦ f j (m-d)) (𝓝[>] 0) atTop) :
    Tendsto (fun d : ℝ ↦ ∏ i, f i (m-d)) (𝓝[>] 0) atTop := by
  classical
  let C := ∏ i ∈ (Finset.univ : Finset (Fin n)).erase j, f i (m-1)
  have hC : 0<C := Finset.prod_pos (fun i _ ↦ hp i _ (by linarith))
  apply tendsto_atTop_mono' _ _ (hs.const_mul_atTop hC)
  filter_upwards [Ioc_mem_nhdsGT (show (0:ℝ)<1 by norm_num)] with d hd
  have ht : m-d<m := by linarith [hd.1]
  have ht' : m-1≤m-d := by linarith [hd.2]
  have hprod : C≤∏ i ∈ (Finset.univ : Finset (Fin n)).erase j, f i (m-d) :=
    Finset.prod_le_prod₀ (fun i _ ↦ (hp i (m-1) (by linarith)).le)
      (fun i _ ↦ (h i).monotoneOn (by show m-1<m; linarith) ht ht')
  calc
    C*f j (m-d) ≤ (∏ i ∈ (Finset.univ : Finset (Fin n)).erase j, f i (m-d))*f j (m-d) :=
      mul_le_mul_of_nonneg_right hprod (hp j _ ht).le
    _ = ∏ i, f i (m-d) := Finset.prod_erase_mul _ _ (Finset.mem_univ j)

theorem transport_obs {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν ν' : Measure ℝ} (h : ν=ν') (s : IIDSample P ν) (i : ℕ) (w : Ω) :
    (h ▸ s : IIDSample P ν').obs i w=s.obs i w := by cases h; rfl

/-- Scalar delta method for arbitrary deterministic diverging rates. -/
theorem scalar_delta {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
    {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
    {m : ℕ → Ω → ℝ} {r : ℕ → ℝ} {x D : ℝ} {φ : ℝ → ℝ} {Z : Ω' → ℝ}
    (hr : Tendsto r atTop atTop) (hm : ∀ n, AEMeasurable (m n) P)
    (hφ : HasDerivAt φ D x) (hφm : Measurable φ)
    (h : TendstoInDistribution (fun n w ↦ r n*(m n w-x)) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun n w ↦ r n*(φ (m n w)-φ x))
      atTop (fun w ↦ D*Z w) (fun _ ↦ P) Q := by
  have hlim := h.continuous_comp (show Continuous (fun z : ℝ ↦ D*z) by fun_prop)
  apply limit_of_sub_tendstoInMeasure hlim
    (fun n ↦ ((hφm.comp_aemeasurable (hm n)).sub_const _).const_mul _)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit h η hη
  have hε' : 0<ε/(R+1) := by positivity
  have he := (Asymptotics.isLittleO_iff.mp hφ.hasFDerivAt.isLittleO) hε'
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp he
  filter_upwards [hT,hr.eventually (eventually_gt_atTop (R/δ+1))] with n hn hrn
  have hr' : 0<r n := by linarith [div_nonneg hR hδ.le]
  refine (measure_mono ?_).trans_lt hn
  intro w hw
  change R < ‖r n*(m n w-x)‖
  by_contra! hsmall
  have hnorm : r n*‖m n w-x‖≤R := by
    simpa [norm_mul,Real.norm_of_nonneg hr'.le] using hsmall
  have hd : ‖m n w-x‖<δ := by
    by_contra! hbad
    have hh := mul_le_mul_of_nonneg_left hbad hr'.le
    have hlt : R<δ*r n := by
      have hh' := (div_lt_iff₀ hδ).mp (show R/δ<r n by linarith)
      linarith
    nlinarith
  have hb := hδ' (show m n w∈Metric.ball x δ from by
    simpa [Metric.mem_ball,dist_eq_norm] using hd)
  change ‖φ (m n w)-φ x-(ContinuousLinearMap.toSpanSingleton ℝ D) (m n w-x)‖≤(ε/(R+1))*‖m n w-x‖ at hb
  rw [ContinuousLinearMap.toSpanSingleton_apply,smul_eq_mul,mul_comm (m n w-x) D] at hb
  change ε≤‖r n*(φ (m n w)-φ x)-D*(r n*(m n w-x))-0‖ at hw
  rw [sub_zero,show r n*(φ (m n w)-φ x)-D*(r n*(m n w-x))=
    r n*(φ (m n w)-φ x-D*(m n w-x)) by ring,norm_mul,Real.norm_of_nonneg hr'.le] at hw
  have hle := mul_le_mul_of_nonneg_left hb hr'.le
  have hbound := mul_le_mul_of_nonneg_left hnorm hε'.le
  have hlt : ε/(R+1)*R<ε := by
    calc
      ε/(R+1)*R<ε/(R+1)*(R+1) := mul_lt_mul_of_pos_left (by linarith) hε'
      _ = ε := div_mul_cancel₀ _ (by positivity)
  nlinarith only [hw,hle,hbound,hlt]

/-- A finite-variance residual score is negligible at a rate faster
than root-n. This is used only with the actual model score, not with
a formal replacement of the endpoint likelihood. -/
theorem centered_l2_negligible {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (sample : IIDSample P ν) {g : ℝ → ℝ} (hg : Measurable g) (hg2 : MemLp g 2 ν)
    {r : ℕ → ℝ} (hr : Tendsto (fun n : ℕ ↦ (n:ℝ)/(r n)^2) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ (∑ i ∈ Finset.range n, (g (sample.obs i w)-
      ∫ x,g x ∂ν))/r n) atTop (fun _ ↦ 0) := by
  let C := ∫ x,g x ∂ν
  let X (n i : ℕ) (w : Ω) := (r n)⁻¹*(g (sample.obs i w)-C)
  let W (n : ℕ) (w : Ω) := ∑ i ∈ Finset.range n,X n i w
  have hx (n i : ℕ) : MemLp (X n i) 2 P :=
    (((sample.law i).memLp_fun_comp hg2).sub (memLp_const C)).const_mul _
  have hW (n : ℕ) : MemLp (W n) 2 P := memLp_finsetSum _ (fun i _ ↦ hx n i)
  have hmean (n i : ℕ) : ∫ w, X n i w ∂P = 0 := by
    unfold X
    rw [integral_const_mul,integral_sub (((sample.law i).memLp_fun_comp hg2).integrable one_le_two)
      (integrable_const C)]
    have he := (sample.law i).integral_comp hg.aestronglyMeasurable
    change (∫ w, g (sample.obs i w) ∂P) = C at he
    rw [he,integral_const,probReal_univ,one_smul,sub_self,mul_zero]
  have hmeanW (n : ℕ) : ∫ w,W n w ∂P=0 := by
    unfold W
    rw [integral_finsetSum _ (fun i _ ↦ (hx n i).integrable one_le_two)]
    simp_rw [hmean,Finset.sum_const_zero]
  have hind (n : ℕ) : iIndepFun (X n) P := by
    exact sample.independent.comp (fun _ x ↦ (r n)⁻¹*(g x-C))
      (fun _ ↦ (hg.sub_const _).const_mul _)
  have hvar (n : ℕ) : Var[W n;P] = ((n:ℝ)/(r n)^2)*Var[g;ν] := by
    rw [show W n = ∑ i ∈ Finset.range n,X n i by funext w; simp [W,Finset.sum_apply],
      IndepFun.variance_sum (fun i _ ↦ hx n i) (fun i _ j _ hij ↦ (hind n).indepFun hij)]
    have he (i : ℕ) : Var[X n i;P] = (r n)⁻¹^2*Var[g;ν] := by
      unfold X
      rw [variance_const_mul,variance_sub_const ((sample.law i).memLp_fun_comp hg2).aestronglyMeasurable]
      congr 1
      have hl := variance_map hg.aemeasurable (sample.law i).aemeasurable
      rw [(sample.law i).map_eq] at hl
      exact hl.symm
    simp_rw [he,Finset.sum_const,Finset.card_range,nsmul_eq_mul,inv_pow]
    ring
  have hvarLim : Tendsto (fun n ↦ Var[W n;P]) atTop (𝓝 0) := by
    simpa [hvar] using hr.mul_const (Var[g;ν])
  have hconv : TendstoInMeasure P W atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have hv := hvarLim.div_const (ε^2)
    rw [zero_div] at hv
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hv
      (fun _ ↦ measureReal_nonneg)
    intro n
    have hh := meas_ge_le_variance_div_sq (hW n) hε
    rw [hmeanW n] at hh
    simp only [sub_zero] at hh
    simpa only [sub_zero, Real.norm_eq_abs,Measure.real] using (ENNReal.toReal_mono ENNReal.ofReal_lt_top.ne hh).trans_eq
      (ENNReal.toReal_ofReal (div_nonneg (variance_nonneg _ _) (sq_nonneg _)))
  convert hconv using 1
  funext n w
  unfold W X
  rw [← Finset.mul_sum,div_eq_mul_inv,mul_comm]

/-- Choose the least bracket satisfying a measurable event; the value
of the selector is zero when no bracket is certified. -/
noncomputable def firstGood {D : Type*} (good : ℕ → D → Prop) (a : ℕ → D → ℝ) (x : D) : ℝ := by
  classical
  exact if h : ∃ k, good k x then a (Nat.find h) x else 0

theorem firstGood_spec {D : Type*} (good : ℕ → D → Prop) (a : ℕ → D → ℝ) {x : D}
    {k : ℕ} (hk : good k x) :
    ∃ j≤k, good j x ∧ firstGood good a x=a j x := by
  classical
  have h : ∃ k,good k x := ⟨k,hk⟩
  exact ⟨Nat.find h,Nat.find_min' h hk,Nat.find_spec h,by simp [firstGood,h]⟩

theorem firstGood_measurable {D : Type*} [MeasurableSpace D] (good : ℕ → D → Prop)
    (a : ℕ → D → ℝ) (hg : ∀ k, MeasurableSet {x | good k x})
    (ha : ∀ k, Measurable (a k)) : Measurable (firstGood good a) := by
  classical
  apply measurable_of_Ioi
  intro q
  let G (k : ℕ) := {x | good k x}
  let C (k : ℕ) := G k ∩ ⋂ j : Fin k,(G j)ᶜ
  have hC (k : ℕ) : MeasurableSet (C k) := (hg k).inter
    (MeasurableSet.iInter fun j ↦ (hg j).compl)
  have he : firstGood good a ⁻¹' Ioi q =
    ((⋂ k,(G k)ᶜ) ∩ {x | q<0}) ∪ ⋃ k,C k ∩ a k ⁻¹' Ioi q := by
    ext x
    by_cases h : ∃ k,good k x
    · have hn : x∈C (Nat.find h) := by
        refine ⟨Nat.find_spec h,?_⟩
        rw [mem_iInter]
        intro j
        exact Nat.find_min h j.isLt
      have huniq (k : ℕ) (hk : x∈C k) : k=Nat.find h := by
        have hk' : Nat.find h≤k := Nat.find_min' h hk.1
        refine le_antisymm ?_ hk'
        by_contra! hh
        have hnot := mem_iInter.mp hk.2 ⟨Nat.find h,hh⟩
        exact hnot (Nat.find_spec h)
      rw [mem_union]
      have hn' : x∉((⋂ k,(G k)ᶜ) ∩ {x | q<0}) := fun hx ↦
        (mem_iInter.mp hx.1 (Nat.find h)) (Nat.find_spec h)
      rw [or_iff_right hn',mem_iUnion]
      change q<firstGood good a x ↔ _
      rw [firstGood,dite_eq_left h]
      constructor
      · intro hx
        exact ⟨Nat.find h,hn,hx⟩
      · rintro ⟨k,hk,hx⟩
        rwa [huniq k hk] at hx
    · have hnot : ∀ k,¬ good k x := fun k hk ↦ h ⟨k,hk⟩
      simp [firstGood,h,G,C,hnot]
  rw [he]
  apply MeasurableSet.union
  · apply MeasurableSet.inter (MeasurableSet.iInter fun k ↦ (hg k).compl)
    by_cases hq : q<0 <;> simp [hq]
  · exact MeasurableSet.iUnion fun k ↦ (hC k).inter ((ha k) measurableSet_Ioi)

end Asymptotics.SupportEdge
