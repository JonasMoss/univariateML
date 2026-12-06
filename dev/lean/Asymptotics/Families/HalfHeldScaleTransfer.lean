module
public import Asymptotics.Families.HalfHeldDriftSign
public import Asymptotics.Families.HalfHeldLaplaceArgmax

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.HalfHeldScaleTransfer
open HalfHeldGlobalConfine HalfHeldCrossingRate SgedHalfFaceExperiment
open SgedHalfHeldChart (total leftWidth rightWidth join)
open SgedRegular (halfMoment sdFactor)

theorem halfDensity_scale {v b : ℝ} (hb : 0<b) (x : ℝ) :
    halfDensity v b x=b⁻¹*halfDensity v 1 (x/b) := by
  unfold halfDensity peak
  rw [one_mul,div_one,mul_inv]
  ring

theorem halfLaw_Iic {v b : ℝ} (hv : 0<v) (hb : 0<b) {t : ℝ} (ht : 0≤t) :
    halfLaw v b (Iic t)=ENNReal.ofReal (∫ x in 0..t,halfDensity v b x) := by
  unfold halfLaw
  rw [withDensity_apply _ measurableSet_Iic,Measure.restrict_restrict measurableSet_Iic]
  have he : Iic t∩Ioi (0:ℝ)=Ioc 0 t := by ext x; simp [and_comm]
  rw [he,intervalIntegral.integral_of_le ht]
  have hp : Continuous (halfDensity v b) := by unfold halfDensity; fun_prop (disch := exact hv.le)
  exact (ofReal_integral_eq_lintegral_ofReal
    (hp.integrableOn_Icc.mono_set Ioc_subset_Icc_self) (ae_of_all _ (halfDensity_nonneg hv hb))).symm

theorem halfLaw_Iic_nonpos {v b t : ℝ} (ht : t≤0) : halfLaw v b (Iic t)=0 := by
  apply measure_mono_null (t:={x | ¬0<x}) (fun x hx h ↦ (not_lt_of_ge ((show x≤t from hx).trans ht)) h)
  exact ae_iff.mp (half_support (v:=v) (b:=b))

theorem scale_law {v b : ℝ} (hv : 0<v) (hb : 0<b) :
    (halfLaw v b).map (fun x ↦ x/b)=halfLaw v 1 := by
  let _ := half_probability hv hb
  let _ := half_probability hv one_pos
  have hm : Measurable (fun x : ℝ ↦ x/b) := by fun_prop
  apply Measure.ext_of_Iic
  intro t
  rw [Measure.map_apply hm measurableSet_Iic,show (fun x : ℝ ↦ x/b) ⁻¹' Iic t=Iic (b*t) by ext x; simp [div_le_iff₀ hb,mul_comm]]
  by_cases ht : 0≤t
  · rw [halfLaw_Iic hv hb (mul_nonneg hb.le ht),halfLaw_Iic hv one_pos ht]
    congr 1
    simp_rw [halfDensity_scale hb]
    rw [intervalIntegral.integral_const_mul,intervalIntegral.integral_comp_div _ hb.ne',
      zero_div,mul_div_cancel_left₀ _ hb.ne',smul_eq_mul,← mul_assoc,inv_mul_cancel₀ hb.ne',one_mul]
  · rw [halfLaw_Iic_nonpos (mul_nonpos_of_nonneg_of_nonpos hb.le (le_of_not_ge ht)),
      halfLaw_Iic_nonpos (le_of_not_ge ht)]

theorem chart_scale (v b w : ℝ) :
    chart v b w=(v,b*(chart v 1 w).2.1,b*(chart v 1 w).2.2.1,b*(chart v 1 w).2.2.2) := by
  unfold chart μ σ SgedHalfHeldChart.join leftWidth rightWidth total
  simp only [one_mul]
  congr 2 <;> ring

theorem ratio_scale {v b : ℝ} (hv : 0<v) (hb : 0<b) (x : ℝ) {w : ℝ} (hw : w∈Icc (0:ℝ) 1) :
    ratio v b x w=ratio v 1 (x/b) w := by
  by_cases h0 : w=0
  · simp [ratio,h0]
  by_cases h1 : w=1
  · rw [h1,ratio,ratio,if_neg (by norm_num : (1:ℝ)≠0),if_neg (by norm_num : (1:ℝ)≠0),if_pos rfl,if_pos rfl]
    have he : x≤2*μ v b ↔ x/b≤2*μ v 1 := by unfold μ; rw [one_mul,div_le_iff₀ hb]; constructor <;> intro h <;> linarith only [h]
    unfold faceDensity
    by_cases h : x≤2*μ v b
    · rw [if_pos h,if_pos (he.mp h),halfDensity_scale hb,halfDensity_scale hb]
      have hf : (2*μ v b-x)/b=2*μ v 1-x/b := by unfold μ; field_simp [hb.ne'] <;> ring
      rw [hf,mul_div_mul_left _ _ (inv_ne_zero hb.ne')]
    · rw [if_neg h,if_neg (fun hh ↦ h (he.mpr hh)),zero_div,zero_div]
  · have hwi : w∈Ioo (0:ℝ) 1 := ⟨lt_of_le_of_ne hw.1 (Ne.symm h0),lt_of_le_of_ne hw.2 h1⟩
    have hq := chart_mem hv one_pos hwi
    have hwidth : 0<(chart v 1 w).2.2.1+(chart v 1 w).2.2.2 := add_pos hq.2.1 hq.2.2
    rw [ratio,ratio,if_neg h0,if_neg h0,if_neg h1,if_neg h1,halfDensity_scale hb]
    have hlog : SgedKernel.logDensity x (chart v b w)=SgedKernel.logDensity (x/b) (chart v 1 w)-log b := by
      rw [chart_scale v b w]
      unfold SgedKernel.logDensity SgedKernel.width SgedKernel.loss
      dsimp only
      have hres (d : ℝ) : x-b*d=b*(x/b-d) := by field_simp [hb.ne'] <;> ring
      have hres' (d : ℝ) : b*d-x=b*(d-x/b) := by field_simp [hb.ne'] <;> ring
      rw [hres,hres',show b*(chart v 1 w).2.2.1+b*(chart v 1 w).2.2.2=b*((chart v 1 w).2.2.1+(chart v 1 w).2.2.2) by ring,
        log_mul hb.ne' hwidth.ne']
      -- Use cancellation of the common positive scale in each clipped residual.
      have hmax (u : ℝ) : max (b*u) 0=b*max u 0 := by rw [mul_max_of_nonneg _ _ hb.le,mul_zero]
      simp_rw [hmax,mul_div_mul_left _ _ hb.ne']
      have hvv : (chart v 1 w).1=v := rfl
      rw [hvv]
      ring
    unfold SgedKernel.density
    rw [hlog,exp_sub,exp_log hb]
    field_simp [hb.ne', (HalfHeldGlobalConfine.half_pos hv one_pos (x/b)).ne']

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def scaledSample {v b : ℝ} (hv : 0<v) (hb : 0<b) (s : IIDSample P (halfLaw v b)) :
    IIDSample P (halfLaw v 1) := by
  have hm : Measurable (fun x : ℝ ↦ x/b) := by fun_prop
  refine {obs:=fun i ω ↦ s.obs i ω/b,independent:=s.independent.comp (fun _ x ↦ x/b) (fun _ ↦ hm),law:=?_}
  intro i
  have h := (s.mapObservations hm).law i
  change HasLaw (fun ω ↦ s.obs i ω/b) ((halfLaw v b).map (fun x ↦ x/b)) P at h
  rw [scale_law hv hb] at h
  exact h

noncomputable def inwardSample (right : Bool) (e : ℝ) {v b : ℝ}
    (s : IIDSample P (translatedLaw right e v b)) : IIDSample P (halfLaw v b) := by
  have hmap : (translatedLaw right e v b).map (toInward right e)=halfLaw v b := by
    unfold translatedLaw
    rw [Measure.map_map (inward_measurable right e) (physical_measurable right e)]
    have he : toInward right e ∘ toPhysical right e=id := funext (inward_physical right e)
    rw [he,Measure.map_id]
  refine {obs := fun i ω ↦ toInward right e (s.obs i ω)
          independent :=s.independent.comp (fun _ ↦ toInward right e) (fun _ ↦ inward_measurable right e)
          law := ?_ }
  intro i
  have h := (s.mapObservations (inward_measurable right e)).law i
  change HasLaw (fun ω ↦ toInward right e (s.obs i ω)) ((translatedLaw right e v b).map (toInward right e)) P at h
  rw [hmap] at h
  exact h

noncomputable def translatedFit (right : Bool) (e : ℝ) {v b : ℝ}
    (s : IIDSample P (translatedLaw right e v b)) (n : ℕ) (ω : Ω) (w : ℝ) :=
  w∈Icc (0:ℝ) 1 ∧ IsMaxOn (fun z ↦ ∏ i∈Finset.range n,translatedRatio right e v b (s.obs i ω) z) (Icc 0 1) w

theorem inward_fit (right : Bool) (e : ℝ) {v b : ℝ}
    (s : IIDSample P (translatedLaw right e v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬HalfHeldPositiveMLE.closedFit (inwardSample right e s) n ω (m.estimate n ω)}) atTop (𝓝 0) := hf

/-- The Laplace boundary law is scale invariant; no normalization of
the true surviving width is imposed on the original estimator. -/
theorem laplace_limit {b : ℝ} (hb : 0<b) (s : IIDSample P (halfLaw 1 b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬HalfHeldPositiveMLE.closedFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (expMeasure 1) := by
  let s' := scaledSample one_pos hb s
  apply HalfHeldLaplaceArgmax.laplace_mle_limit s' m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hbad hg
  apply hbad
  refine ⟨hg.1,fun z hz ↦ ?_⟩
  have he (w : ℝ) (hw : w∈Icc (0:ℝ) 1) : (∏ i∈Finset.range n,ratio 1 1 (s'.obs i ω) w)=
      ∏ i∈Finset.range n,ratio 1 b (s.obs i ω) w := by
    apply Finset.prod_congr rfl
    intro i hi
    change ratio 1 1 (s.obs i ω/b) w = ratio 1 b (s.obs i ω) w
    exact (ratio_scale one_pos hb (s.obs i ω) hw).symm
  change (∏ i∈Finset.range n,ratio 1 1 (s'.obs i ω) z)≤∏ i∈Finset.range n,ratio 1 1 (s'.obs i ω) (m.estimate n ω)
  rw [he z hz,he _ hg.1]
  exact hg.2 hz

/-- Both orientations, all widths, subunit shape: the cofinal compact
Poisson argmax laws determine the global leakage-fraction limit. -/
theorem translated_subunit_limit (right : Bool) (e : ℝ) {v b : ℝ}
    (hv : 0<v) (hb : 0<b) (hv1 : v<1)
    (s : IIDSample P (translatedLaw right e v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    ∃ L : ProbabilityMeasure ℝ,
      TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      Tendsto (fun A : ℝ ↦ HalfHeldPositiveMLE.windowLaw hv hb
        (HalfHeldPositiveMLE.goodRadius_spec hv hb ((HalfHeldDriftSign.drift_sign hv hb).1 hv1) A).2)
        atTop (𝓝 L) :=
  HalfHeldPositiveMLE.positive_drift_mle_limit hv hb ((HalfHeldDriftSign.drift_sign hv hb).1 hv1)
    (inwardSample right e s) m (inward_fit right e s m hf)

/-- Both orientations at the critical Laplace shape. -/
theorem translated_laplace_limit (right : Bool) (e : ℝ) {b : ℝ}
    (hb : 0<b) (s : IIDSample P (translatedLaw right e 1 b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    TendstoInDistribution (fun (n:ℕ) ω ↦ (n:ℝ)*m.estimate n ω) atTop id (fun _ ↦ P) (expMeasure 1) :=
  laplace_limit hb (inwardSample right e s) m (inward_fit right e s m hf)

/-- Both orientations, superunit shape: exact boundary selection with
probability tending to one (stronger than convergence at the n-rate). -/
theorem translated_superunit_exact (right : Bool) (e : ℝ) {v b : ℝ}
    (hv : 0<v) (hb : 0<b) (hv1 : 1<v)
    (s : IIDSample P (translatedLaw right e v b)) (m : EstimatorSequence Ω ℝ)
    (hf : Tendsto (fun n ↦ P {ω | ¬translatedFit right e s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω≠0}) atTop (𝓝 0) := by
  have hn := (HalfHeldDriftSign.drift_sign hv hb).2 hv1
  unfold HalfHeldPositiveMLE.drift at hn
  let s' := inwardSample right e s
  apply negative_drift_exact hv hb (by linarith only [hn]) s' m
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (inward_fit right e s m hf)
    (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun ω h hfit ↦ h (HalfHeldPositiveMLE.closedFit_competitive s' hfit))

end Sample
#print axioms translated_subunit_limit
#print axioms translated_laplace_limit
#print axioms translated_superunit_exact
#print axioms laplace_limit
#print axioms ratio_scale
end Asymptotics.HalfHeldScaleTransfer
end
