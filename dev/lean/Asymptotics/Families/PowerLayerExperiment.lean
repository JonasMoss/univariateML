module

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
public import Asymptotics.Families.BurrParetoTail
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.Probability.Independence.Integration

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.PowerLayerExperiment

/-- Log-distance to a power or Pareto endpoint has a jump edge,
regardless of the value of the physical shape. -/
theorem exponential_edge {a : ℝ} (ha : 0<a) :
    Edge.EdgeLaw (expMeasure a) a 1 := by
  let := isProbabilityMeasure_expMeasure ha
  refine ⟨one_pos,ha,?_,?_⟩
  · have hz : (expMeasure a) (Iic (0:ℝ))=0 := by
      rw [← ofReal_cdf,cdf_expMeasure_eq ha]
      simp
    rw [ae_iff]
    simpa only [not_lt,← Set.Iic_def] using hz
  · have hd : HasDerivAt (fun x : ℝ ↦ 1-exp (-a*x)) a 0 := by
      have h := (((hasDerivAt_id (0:ℝ)).const_mul (-a)).exp.const_sub 1)
      simpa using h
    have h := hd.tendsto_slope
    refine (h.mono_left (nhdsWithin_mono _ (fun x hx ↦ ?_))).congr' ?_
    · exact ne_of_gt (show 0<x from hx)
    · filter_upwards [self_mem_nhdsWithin] with x (hx:0<x)
      rw [← cdf_eq_real,cdf_expMeasure_eq ha,if_pos hx.le]
      simp [slope,Real.rpow_one,div_eq_mul_inv]
      ring

/-- The same n-normalized exponential envelope controls the far tail of
the softplus and exponential contact losses. -/
theorem uniform_tail {a B V R : ℝ} (ha : 0<a) (hV : 0<V)
    (hR : 0≤R) (hBR : B≤R) {n : ℕ} (hn : 0<n)
    (g : ℝ → ℝ) (hg : Measurable g)
    (h0 : ∀ y ∈ Ioi (R/(n:ℝ)), 0≤g y)
    (hbound : ∀ y ∈ Ioi (R/(n:ℝ)), g y≤exp ((B-(n:ℝ)*y)/V)) :
    (n:ℝ)*(∫ y in Ioi (R/(n:ℝ)), g y ∂expMeasure a) ≤
      a*V*exp ((B-R)/V) := by
  let := isProbabilityMeasure_expMeasure ha
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let S := Ioi (R/(n:ℝ))
  have hmeas : Measurable (fun y : ℝ ↦ exp ((B-(n:ℝ)*y)/V)) := by fun_prop
  have hi : Integrable (fun y : ℝ ↦ exp ((B-(n:ℝ)*y)/V)) ((expMeasure a).restrict S) := by
    refine ⟨hmeas.aestronglyMeasurable,HasFiniteIntegral.of_bounded (C:=1) ?_⟩
    filter_upwards [ae_restrict_mem (μ:=expMeasure a) (s:=S) measurableSet_Ioi] with y hy
    have hy' : R < (n:ℝ)*y := by
      have h := (div_lt_iff₀ hnR).mp hy
      linarith
    rw [Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    exact exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (by linarith) hV.le)
  have hg0 : ∀ᵐ y ∂(expMeasure a).restrict S, 0≤g y := by
    filter_upwards [ae_restrict_mem (μ:=expMeasure a) (s:=S) measurableSet_Ioi] with y hy
    exact h0 y hy
  have hgg : ∀ᵐ y ∂(expMeasure a).restrict S, g y≤exp ((B-(n:ℝ)*y)/V) := by
    filter_upwards [ae_restrict_mem (μ:=expMeasure a) (s:=S) measurableSet_Ioi] with y hy
    exact hbound y hy
  have hgi : Integrable g ((expMeasure a).restrict S) :=
    hi.mono' hg.aestronglyMeasurable (by
      filter_upwards [hg0,hgg] with y hy0 hyb
      simpa [Real.norm_eq_abs,abs_of_nonneg hy0] using hyb)
  calc
    _ ≤ (n:ℝ)*(∫ y in S,exp ((B-(n:ℝ)*y)/V) ∂expMeasure a) :=
      mul_le_mul_of_nonneg_left (integral_mono_ae hgi hi hgg) hnR.le
    _ ≤ _ := BurrParetoEdge.tail_envelope_integral ha hV hR hn

/-- Exact Jacobian on the n-rescaled log-distance axis. -/
theorem scaled_integral {a : ℝ} (ha : 0<a) {n : ℕ} (hn : 0<n)
    (g : ℝ → ℝ) :
    (n:ℝ)*(∫ y,g ((n:ℝ)*y) ∂expMeasure a) =
      a*(∫ z, (Ici (0:ℝ)).indicator g z * exp (-a*z/(n:ℝ))) := by
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let f (z : ℝ) := (Ici (0:ℝ)).indicator g z * exp (-a*z/(n:ℝ))
  have he : expMeasure a=volume.withDensity (exponentialPDF a) := rfl
  have hm : Measurable (exponentialPDF a) := (measurable_exponentialPDFReal a).ennreal_ofReal
  have ht : ∀ᵐ y ∂(volume:Measure ℝ), exponentialPDF a y < ∞ := ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  rw [he,integral_withDensity_eq_integral_toReal_smul hm ht]
  have hf : (fun y ↦ (exponentialPDF a y).toReal • g ((n:ℝ)*y)) =
      fun y ↦ a*f ((n:ℝ)*y) := by
    funext y
    by_cases hy : 0≤y
    · rw [exponentialPDF_of_nonneg hy,ENNReal.toReal_ofReal (by positivity),smul_eq_mul]
      unfold f
      rw [indicator_of_mem (show (n:ℝ)*y∈Ici 0 from mul_nonneg hnR.le hy)]
      have h : -a*((n:ℝ)*y)/(n:ℝ)=-(a*y) := by field_simp
      rw [h]
      ring
    · rw [exponentialPDF_of_neg (lt_of_not_ge hy)]
      unfold f
      rw [indicator_of_notMem (show (n:ℝ)*y∉Ici 0 from not_le_of_gt
        (mul_neg_of_pos_of_neg hnR (lt_of_not_ge hy)))]
      simp
  rw [hf,integral_const_mul,Measure.integral_comp_mul_left,smul_eq_mul,abs_of_pos (inv_pos.mpr hnR)]
  change _ = a * ∫ z, f z
  field_simp

/-- Generic integrable layer kernels have the limiting intensity a dz.
No continuity in the observation is required. -/
theorem scaled_integral_limit {a : ℝ} (ha : 0<a) (g : ℝ → ℝ)
    (hg : Measurable g) (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ y,g ((n:ℝ)*y) ∂expMeasure a))
      atTop (𝓝 (a*∫ z,(Ici (0:ℝ)).indicator g z)) := by
  have hD : Tendsto
      (fun n : ℕ ↦ ∫ z, (Ici (0:ℝ)).indicator g z*exp (-a*z/(n:ℝ)))
      atTop (𝓝 (∫ z,(Ici (0:ℝ)).indicator g z)) := by
    apply tendsto_integral_of_dominated_convergence (fun z ↦ ‖(Ici (0:ℝ)).indicator g z‖)
    · intro n
      exact ((hg.indicator measurableSet_Ici).mul (by fun_prop)).aestronglyMeasurable
    · exact hgi.norm
    · intro n
      apply ae_of_all
      intro z
      by_cases hz : 0≤z
      · rw [norm_mul,Real.norm_eq_abs (exp _),abs_of_pos (exp_pos _)]
        exact mul_le_of_le_one_right (norm_nonneg _) (exp_le_one_iff.mpr
          (div_nonpos_of_nonpos_of_nonneg (by nlinarith) (Nat.cast_nonneg n)))
      · rw [indicator_of_notMem (show z∉Ici (0:ℝ) from hz)]
        simp
    · apply ae_of_all
      intro z
      have h : Tendsto (fun n : ℕ ↦ -a*z/(n:ℝ)) atTop (𝓝 0) :=
        tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
      have he := Real.continuous_exp.continuousAt.tendsto.comp h
      simpa [Function.comp_def] using he.const_mul ((Ici (0:ℝ)).indicator g z)
  apply (hD.const_mul a).congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact (scaled_integral ha hn g).symm

/-- Density version of the intensity calculation, needed for the
conditional-Weibull log edge. The density need not be exponential. -/
theorem bounded_density_intensity (f g : ℝ → ℝ) {C : ℝ}
    (hf : Measurable f) (hg : Measurable g)
    (hf0 : ∀ x≥0, 0≤f x) (hfC : ∀ x≥0, f x≤C)
    (hcont : ContinuousAt f 0) (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    let ν := volume.withDensity (fun x ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator f x))
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ y,g ((n:ℝ)*y) ∂ν)) atTop
      (𝓝 (f 0*∫ z,(Ici (0:ℝ)).indicator g z)) := by
  intro ν
  let F (n : ℕ) (z : ℝ) := (Ici (0:ℝ)).indicator g z*f (z/(n:ℝ))
  have hD : Tendsto (fun n : ℕ ↦ ∫ z,F n z) atTop
      (𝓝 (∫ z,(Ici (0:ℝ)).indicator g z*f 0)) := by
    apply tendsto_integral_of_dominated_convergence
      (fun z ↦ C*‖(Ici (0:ℝ)).indicator g z‖)
    · intro n
      exact ((hg.indicator measurableSet_Ici).mul (hf.comp (by fun_prop))).aestronglyMeasurable
    · exact hgi.norm.const_mul C
    · intro n
      apply ae_of_all
      intro z
      by_cases hz : 0≤z
      · unfold F
        rw [norm_mul,Real.norm_eq_abs (f _),abs_of_nonneg (hf0 _ (div_nonneg hz (Nat.cast_nonneg n))),mul_comm C]
        exact mul_le_mul_of_nonneg_left (hfC _ (div_nonneg hz (Nat.cast_nonneg n))) (norm_nonneg _)
      · unfold F
        rw [indicator_of_notMem (show z∉Ici (0:ℝ) from hz)]
        simp
    · apply ae_of_all
      intro z
      have h : Tendsto (fun n : ℕ ↦ z/(n:ℝ)) atTop (𝓝 0) :=
        tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
      exact (hcont.tendsto.comp h).const_mul ((Ici (0:ℝ)).indicator g z)
  have H : (∫ z,(Ici (0:ℝ)).indicator g z*f 0)=f 0*∫ z,(Ici (0:ℝ)).indicator g z := by
    simp_rw [mul_comm _ (f 0)]
    rw [integral_const_mul]
  rw [H] at hD
  refine hD.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hmeas : Measurable (fun x ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator f x)) :=
    (hf.indicator measurableSet_Ici).ennreal_ofReal
  have ht : ∀ᵐ x ∂(volume:Measure ℝ), ENNReal.ofReal ((Ici (0:ℝ)).indicator f x)<∞ :=
    ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top
  have he : (fun y : ℝ ↦ (ENNReal.ofReal ((Ici (0:ℝ)).indicator f y)).toReal • g ((n:ℝ)*y)) =
      fun y ↦ F n ((n:ℝ)*y) := by
    funext y
    by_cases hy : 0≤y
    · rw [indicator_of_mem (show y∈Ici (0:ℝ) from hy),ENNReal.toReal_ofReal (hf0 y hy),smul_eq_mul]
      unfold F
      rw [indicator_of_mem (show (n:ℝ)*y∈Ici 0 from mul_nonneg hnR.le hy),
        show (n:ℝ)*y/(n:ℝ)=y by field_simp]
      ring
    · unfold F
      rw [indicator_of_notMem (show y∉Ici (0:ℝ) from hy),
        indicator_of_notMem (show (n:ℝ)*y∉Ici (0:ℝ) from not_le_of_gt
          (mul_neg_of_pos_of_neg hnR (lt_of_not_ge hy)))]
      simp
  symm
  change (n:ℝ)*(∫ y,g ((n:ℝ)*y) ∂volume.withDensity
    (fun x ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator f x)))=_
  rw [integral_withDensity_eq_integral_toReal_smul hmeas ht,he,
    Measure.integral_comp_mul_left,smul_eq_mul,abs_of_pos (inv_pos.mpr hnR)]
  field_simp

/-- The nonexponential PGW conditional-Weibull log-distance density.
Its right density at zero is the surviving hazard k. -/
noncomputable def conditionalDensity (k d : ℝ) : ℝ :=
    k*exp (k*d+1-exp (k*d))

theorem conditionalDensity_bound {k : ℝ} (hk : 0<k) (d : ℝ) :
    0<conditionalDensity k d ∧ conditionalDensity k d≤k := by
  unfold conditionalDensity
  refine ⟨mul_pos hk (exp_pos _),?_⟩
  exact mul_le_of_le_one_right hk.le (exp_le_one_iff.mpr (by linarith [add_one_le_exp (k*d)]))

theorem conditionalDensity_integral {k : ℝ} (hk : 0<k) :
    (∫ d in Ioi (0:ℝ), conditionalDensity k d)=1 := by
  let F (d : ℝ) := 1-exp (1-exp (k*d))
  have hd (d : ℝ) : HasDerivAt F (conditionalDensity k d) d := by
    unfold F conditionalDensity
    have h := ((((hasDerivAt_id d).const_mul k).exp.const_sub 1).exp.const_sub 1)
    convert h using 1
    · rfl
    · simp only [id_eq]
      rw [show k*d+1-exp (k*d)=k*d+(1-exp (k*d)) by ring,exp_add]
      ring
  have ht : Tendsto F atTop (𝓝 1) := by
    have he := tendsto_exp_atTop.comp (tendsto_id.const_mul_atTop hk)
    have hh : Tendsto (fun d : ℝ ↦ 1-exp (k*d)) atTop atBot :=
      tendsto_atBot_add_const_left atTop 1 (tendsto_neg_atTop_atBot.comp he)
    simpa [F,Function.comp_def] using (tendsto_exp_atBot.comp hh).const_sub 1
  have h0 : F 0=0 := by simp [F]
  simpa [h0] using integral_Ioi_of_hasDerivAt_of_nonneg
    (a:=0) (hd 0).continuousAt.continuousWithinAt
    (fun x _ ↦ hd x) (fun x _ ↦ (conditionalDensity_bound hk x).1.le) ht

/-- The actual conditional-Weibull distance law has the same jump
intensity scaling, with its own coefficient rather than a fictitious
exponentially distributed distance. -/
theorem conditional_intensity {k : ℝ} (hk : 0<k)
    (g : ℝ → ℝ) (hg : Measurable g) (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    let ν := volume.withDensity (fun x ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator (conditionalDensity k) x))
    Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ y,g ((n:ℝ)*y) ∂ν)) atTop
      (𝓝 (k*∫ z,(Ici (0:ℝ)).indicator g z)) := by
  have hcont : Continuous (conditionalDensity k) := by unfold conditionalDensity; fun_prop
  have h := bounded_density_intensity (conditionalDensity k) g hcont.measurable hg
    (fun x _ ↦ (conditionalDensity_bound hk x).1.le)
    (fun x _ ↦ (conditionalDensity_bound hk x).2) hcont.continuousAt hgi
  simpa [conditionalDensity] using h

noncomputable def conditionalLaw (k : ℝ) : Measure ℝ :=
    volume.withDensity (fun x ↦ ENNReal.ofReal ((Ici (0:ℝ)).indicator (conditionalDensity k) x))

theorem conditionalLaw_probability {k : ℝ} (hk : 0<k) :
    IsProbabilityMeasure (conditionalLaw k) := by
  have hmeas : Measurable ((Ici (0:ℝ)).indicator (conditionalDensity k)) :=
    (show Continuous (conditionalDensity k) from by unfold conditionalDensity; fun_prop).measurable.indicator measurableSet_Ici
  have hpos : ∀ x, 0≤(Ici (0:ℝ)).indicator (conditionalDensity k) x := fun x ↦
    indicator_nonneg (fun _ _ ↦ (conditionalDensity_bound hk _).1.le) _
  have hI : ∫ x,(Ici (0:ℝ)).indicator (conditionalDensity k) x=1 := by
    rw [integral_indicator measurableSet_Ici,integral_Ici_eq_integral_Ioi,conditionalDensity_integral hk]
  have hi : Integrable ((Ici (0:ℝ)).indicator (conditionalDensity k)) :=
    Integrable.of_integral_ne_zero (by rw [hI]; norm_num)
  constructor
  unfold conditionalLaw
  rw [withDensity_apply _ MeasurableSet.univ,Measure.restrict_univ,
    ← ofReal_integral_eq_lintegral_ofReal hi (ae_of_all _ hpos),hI]
  simp

theorem laplace_functional_of_intensity {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure ℝ} [IsProbabilityMeasure ν] {a : ℝ}
    (s : IIDSample P ν) (g : ℝ → ℝ)
    (hg : Measurable g) (hg0 : ∀ x, 0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g))
    (hI : ∀ h : ℝ → ℝ, Measurable h → Integrable ((Ici (0:ℝ)).indicator h) →
      Tendsto (fun n : ℕ ↦ (n:ℝ)*(∫ y,h ((n:ℝ)*y) ∂ν))
        atTop (𝓝 (a*∫ z,(Ici (0:ℝ)).indicator h z))) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z)))) := by
  let h (z : ℝ) := 1-exp (-g z)
  have hm : Measurable h := by unfold h; fun_prop
  have h0 (z : ℝ) : 0≤h z := by
    unfold h
    linarith [exp_le_one_iff.mpr (neg_nonpos.mpr (hg0 z))]
  have hb (z : ℝ) : h z≤g z := by
    unfold h
    linarith [add_one_le_exp (-g z)]
  have hi : Integrable ((Ici (0:ℝ)).indicator h) := by
    apply hgi.mono' (hm.indicator measurableSet_Ici).aestronglyMeasurable
    apply ae_of_all
    intro z
    by_cases hz : 0≤z
    · simp only [indicator_of_mem (show z∈Ici (0:ℝ) from hz),Real.norm_eq_abs]
      rw [abs_of_nonneg (h0 z)]
      exact hb z
    · simp [indicator_of_notMem (show z∉Ici (0:ℝ) from hz)]
  have hl := (hI h hm hi).neg
  have hpow := Real.tendsto_one_add_pow_exp_of_tendsto
    (show Tendsto (fun n : ℕ ↦ (n:ℝ)*(-(∫ x,h ((n:ℝ)*x) ∂ν))) atTop
      (𝓝 (-a*∫ z,(Ici (0:ℝ)).indicator h z)) from by simpa [mul_neg,neg_mul] using hl)
  refine hpow.congr fun n ↦ ?_
  let f (x : ℝ) := exp (-g ((n:ℝ)*x))
  have hf : Measurable f := by unfold f; fun_prop
  have hfi : Integrable f (ν) :=
    ⟨hf.aestronglyMeasurable,HasFiniteIntegral.of_bounded (C:=1)
      (ae_of_all _ fun x ↦ by
        rw [Real.norm_eq_abs,abs_of_pos (exp_pos _)]
        exact exp_le_one_iff.mpr (neg_nonpos.mpr (hg0 _)))⟩
  have hEq : (∫ x, f x ∂ν) = 1-(∫ x,h ((n:ℝ)*x) ∂ν) := by
    change _ = 1-(∫ x, 1-f x ∂ν)
    rw [integral_sub (integrable_const _) hfi]
    simp
  change (1+-(∫ x,h ((n:ℝ)*x) ∂ν))^n = _
  rw [← sub_eq_add_neg,← hEq]
  have he (ω : Ω) : exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω))) =
      ∏ i : Fin n,f (s.obs i ω) := by
    rw [← Finset.sum_neg_distrib,Real.exp_sum]
  simp_rw [he]
  rw [(s.independent.precomp Fin.val_injective).integral_fun_prod_comp
    (fun i : Fin n ↦ (s.law i).aemeasurable)
    (fun _ ↦ hf.aestronglyMeasurable)]
  have he' (i : Fin n) : (∫ ω, f (s.obs i ω) ∂P) = ∫ x,f x ∂ν :=
    (s.law i).integral_comp hf.aestronglyMeasurable
  simp [he']

theorem laplace_functional {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ} (ha : 0<a)
    (s : IIDSample P (expMeasure a)) (g : ℝ → ℝ)
    (hg : Measurable g) (hg0 : ∀ x, 0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω))) ∂P)
      atTop (𝓝 (exp (-a*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z)))) := by
  let := isProbabilityMeasure_expMeasure ha
  exact laplace_functional_of_intensity s g hg hg0 hgi (fun h hm hi ↦ scaled_integral_limit ha h hm hi)

theorem conditional_laplace_functional {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {k : ℝ} (hk : 0<k) (s : IIDSample P (conditionalLaw k))
    (g : ℝ → ℝ) (hg : Measurable g) (hg0 : ∀ x, 0≤g x)
    (hgi : Integrable ((Ici (0:ℝ)).indicator g)) :
    Tendsto (fun n : ℕ ↦ ∫ ω, exp (-(∑ i : Fin n,g ((n:ℝ)*s.obs i ω))) ∂P)
      atTop (𝓝 (exp (-k*(∫ z,(Ici (0:ℝ)).indicator (fun z ↦ 1-exp (-g z)) z)))) := by
  let := conditionalLaw_probability hk
  exact laplace_functional_of_intensity s g hg hg0 hgi (fun h hm hi ↦ conditional_intensity hk h hm hi)

end Asymptotics.PowerLayerExperiment
