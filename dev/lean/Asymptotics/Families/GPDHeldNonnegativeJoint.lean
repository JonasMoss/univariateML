module

public import Asymptotics.Families.GPDHeldShapeJointSupport
public import Asymptotics.Families.GPDHeldShapeRegular
public import Asymptotics.Families.JumpScaleExamples
import all Asymptotics.Threshold.JumpReduction
import all Asymptotics.Threshold.Exponential
import UnivariateML.Family.LocScaleGPD

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Endpoint.GPDJoint
open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {Q : Measure ℝ}

/-- The actual finite log-likelihood with fixed shape and unrestricted threshold
and positive scale, with failure events allowed at small sample sizes. -/
def HeldPhysicalFits (s : IIDSample P Q) (ξ : ℝ)
    (M A : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ (
    A.estimate n ω ∈ UnivariateML.GPD.scaleDomain
      (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) ξ ∧
    ∀ m a, a ∈ UnivariateML.GPD.scaleDomain (fun i : Fin n ↦ s.obs i ω-m) ξ →
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-m) a ξ ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) (A.estimate n ω) ξ)})
    atTop (𝓝 0)

private theorem min_le_obs (s : IIDSample P Q) {n : ℕ} (hn : 0<n) (ω : Ω) (i : Fin n) :
    sampleMin s n ω ≤ s.obs i ω := by
  rw [sampleMin,dif_pos (Finset.nonempty_range_iff.mpr hn.ne')]
  exact Finset.inf'_le _ (Finset.mem_range.mpr i.isLt)

private theorem heldPhysical_min {n : ℕ} (hn : 0<n) {ξ : ℝ} (hξ : -1<ξ)
    (s : IIDSample P Q) (ω : Ω) {m a : ℝ}
    (ha : a ∈ UnivariateML.GPD.scaleDomain (fun i : Fin n ↦ s.obs i ω-m) ξ)
    (hm : ∀ t b, b ∈ UnivariateML.GPD.scaleDomain (fun i : Fin n ↦ s.obs i ω-t) ξ →
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-t) b ξ ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-m) a ξ) :
    m = sampleMin s n ω := by
  have hmin : ∀ i : Fin n, sampleMin s n ω ≤ s.obs i ω :=
    fun i ↦ min_le_obs s hn ω i
  have hle : m ≤ sampleMin s n ω := by
    rw [sampleMin, dif_pos (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.le_inf' _ _ (fun i hi ↦ sub_nonneg.mp (ha.2 ⟨i,Finset.mem_range.mp hi⟩).1)
  by_contra h
  have hh := UnivariateML.LocScaleGPD.nonuniform_location_strict hn
    (fun i : Fin n ↦ s.obs i ω) hξ.ne' ⟨hξ.le,ha⟩ hmin (lt_of_le_of_ne hle h)
  exact hh.2.not_ge (hm _ _ hh.1.2)

/-- Conversion to the Pareto-II width coordinate beta = sigma / xi. -/
noncomputable def positiveWidth (ξ : ℝ) (A : EstimatorSequence Ω ℝ) : EstimatorSequence Ω ℝ where
  estimate n ω := A.estimate n ω/ξ
  measurable_estimate n := (A.measurable_estimate n).div_const ξ

private theorem positive_jump_max {ξ : ℝ} (hξ : 0<ξ)
    (s : IIDSample P Q) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s ξ M A) :
    JumpMaximizes s (fun y t ↦ -Real.log t-(1/ξ+1)*Real.log (1+y/t))
      (Ioi 0) (positiveWidth ξ A) := by
  unfold JumpMaximizes HeldPhysicalFits at *
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro ω hw
  by_contra hg
  have hg' := not_not.mp hg
  obtain ⟨ha,hm⟩ := hg'
  have hloc := heldPhysical_min hn (show -1<ξ by linarith) s ω ha hm
  let y (i : Fin n) := s.obs i ω-sampleMin s n ω
  have hy (i : Fin n) : 0≤y i := sub_nonneg.mpr (min_le_obs s hn ω i)
  have hd (t : ℝ) (ht : 0<t) : ξ*t ∈ UnivariateML.GPD.scaleDomain y ξ :=
    ⟨mul_pos hξ ht,fun i ↦ ⟨hy i,by rw [if_neg (show ξ ≠ -1 by linarith)]; exact add_pos_of_pos_of_nonneg (mul_pos hξ ht) (mul_nonneg hξ.le (hy i))⟩⟩
  have he (t : ℝ) (ht : 0<t) :
      UnivariateML.GPD.logLik y (ξ*t) ξ =
        (∑ i ∈ Finset.range n, (-Real.log t-(1/ξ+1)*
          Real.log (1+(s.obs i ω-sampleMin s n ω)/t))) - (n:ℝ)*Real.log ξ := by
    unfold UnivariateML.GPD.logLik
    rw [← Fin.sum_univ_eq_sum_range]
    have hterm (i : Fin n) : UnivariateML.GPD.logDensity (ξ*t) ξ (y i) =
      (-Real.log t-(1/ξ+1)*Real.log (1+y i/t))-Real.log ξ := by
      unfold UnivariateML.GPD.logDensity UnivariateML.GPD.logRatio
      rw [if_neg hξ.ne',Real.log_mul hξ.ne' ht.ne',
        show ξ*(y i/(ξ*t))=y i/t by field_simp]
      field_simp
      <;> ring
    simp_rw [hterm,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul]
    rfl
  have hA : 0<(positiveWidth ξ A).estimate n ω := div_pos ha.1 hξ
  apply hw
  refine ⟨hA,?_⟩
  intro t ht
  have ht' : 0<t := ht
  have h := hm (sampleMin s n ω) (ξ*t) (hd t ht')
  rw [hloc] at h
  change UnivariateML.GPD.logLik y (ξ*t) ξ ≤ UnivariateML.GPD.logLik y (A.estimate n ω) ξ at h
  have hscale : ξ*(positiveWidth ξ A).estimate n ω=A.estimate n ω := by
    change ξ*(A.estimate n ω/ξ)=A.estimate n ω
    field_simp
  rw [← hscale,he t ht',he _ hA] at h
  exact (sub_le_sub_iff_right ((n:ℝ)*Real.log ξ)).mp h

/-- Positive-shape joint GPD limit in the Pareto-II width chart.  No
likelihood restriction beyond the fixed shape is imposed. -/
theorem heldPositive_width_joint {μ β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law μ β (1/ξ))) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s ξ M A) :
    let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
    Consistent P (positiveWidth ξ A).estimate β ∧
      TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω-μ),
        rootNError (positiveWidth ξ A).estimate β n ω)) atTop id (fun _ ↦ P)
        ((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 (β^2*(1/ξ+2)/(1/ξ)).toNNReal)) := by
  exact pareto2_held_shape_joint_limit hβ (one_div_pos.mpr hξ) s _
    (positive_jump_max hξ s M A hf)

/-- Transfer the minimum coordinate to the actual estimator, allowing
the same vanishing exceptional set as the global-fit assumption. -/
private theorem physical_min_pair_transfer {R : Measure (ℝ×ℝ)} [IsProbabilityMeasure R]
    {μ ξ : ℝ} (hξ : -1<ξ) (s : IIDSample P Q) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s ξ M A) {Z : ℕ→Ω→ℝ}
    (hz : ∀ n, AEMeasurable (Z n) P)
    (h : TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω-μ),Z n ω))
      atTop id (fun _ ↦ P) R) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(M.estimate n ω-μ),Z n ω))
      atTop id (fun _ ↦ P) R := by
  apply limit_of_sub_tendstoInMeasure h
    (fun n ↦ (((M.measurable_estimate n).sub_const μ).const_mul (n:ℝ)).aemeasurable.prodMk (hz n))
  unfold HeldPhysicalFits at hf
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro ω hw
  by_contra hg
  obtain ⟨ha,hm⟩ := not_not.mp hg
  have hmin := heldPhysical_min hn hξ s ω ha hm
  change ε ≤ ‖((n:ℝ)*(M.estimate n ω-μ),Z n ω)-
    ((n:ℝ)*(sampleMin s n ω-μ),Z n ω)-0‖ at hw
  rw [hmin,sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

/-- Positive-shape limit in the reported physical scale coordinate. -/
theorem heldPositive_physical_limit {μ β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law μ β (1/ξ))) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s ξ M A) :
    let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(M.estimate n ω-μ),
        rootNError A.estimate (ξ*β) n ω)) atTop id (fun _ ↦ P)
      ((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 ((ξ*β)^2*(1+2*ξ)).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
  have h := (heldPositive_width_joint hβ hξ s M A hf).2
  let f : ℝ×ℝ → ℝ×ℝ := Prod.map id (fun x ↦ ξ*x)
  have hcont : Continuous f := by unfold f; fun_prop
  have H := h.continuous_comp hcont
  have he (n : ℕ) : f ∘ (fun ω ↦ ((n:ℝ)*(sampleMin s n ω-μ),
      rootNError (positiveWidth ξ A).estimate β n ω)) =
      (fun ω ↦ ((n:ℝ)*(sampleMin s n ω-μ),rootNError A.estimate (ξ*β) n ω)) := by
    funext ω
    apply Prod.ext
    · rfl
    · change ξ*(Real.sqrt n*(A.estimate n ω/ξ-β)) =
        Real.sqrt n*(A.estimate n ω-ξ*β)
      field_simp
      <;> ring
  have hmap : ((expMeasure ((1/ξ)/β)).prod
      (gaussianReal 0 (β^2*(1/ξ+2)/(1/ξ)).toNNReal)).map f =
      ((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 ((ξ*β)^2*(1+2*ξ)).toNNReal)) := by
    unfold f
    rw [← Measure.map_prod_map _ _ measurable_id (by fun_prop),Measure.map_id,
      gaussianReal_map_const_mul,mul_zero]
    congr 2
    apply NNReal.eq
    simp only [NNReal.coe_mul,Real.coe_toNNReal',NNReal.coe_mk]
    rw [max_eq_left (by positivity : 0≤β^2*(1/ξ+2)/(1/ξ)),
      max_eq_left (by positivity : 0≤(ξ*β)^2*(1+2*ξ))]
    field_simp
    <;> ring
  have h' : TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(sampleMin s n ω-μ),
        rootNError A.estimate (ξ*β) n ω)) atTop id (fun _ ↦ P)
      ((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 ((ξ*β)^2*(1+2*ξ)).toNNReal)) := by
    refine ⟨fun n ↦ he n ▸ H.forall_aemeasurable n,measurable_id.aemeasurable,?_⟩
    have hh := H.tendsto
    have eq : (⟨_, inferInstance⟩ : ProbabilityMeasure (ℝ×ℝ)) =
      ⟨((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 ((ξ*β)^2*(1+2*ξ)).toNNReal)),inferInstance⟩ :=
      Subtype.ext (show (_ : Measure (ℝ×ℝ)).map (f ∘ id) = _ from hmap)
    rw [eq] at hh
    simp only [Measure.map_id]
    apply hh.congr'
    exact Eventually.of_forall fun n ↦ Subtype.ext (congrArg (fun g ↦ P.map g) (he n))
  exact physical_min_pair_transfer (by linarith) s M A hf
    (fun n ↦ (((A.measurable_estimate n).sub_const _).const_mul _).aemeasurable) h'

private theorem zeroScale_eq {n : ℕ} (hn : 0<n) (s : IIDSample P Q)
    (ω : Ω) {m a : ℝ}
    (ha : a ∈ UnivariateML.GPD.scaleDomain (fun i : Fin n ↦ s.obs i ω-m) 0)
    (hm : ∀ t b, b ∈ UnivariateML.GPD.scaleDomain (fun i : Fin n ↦ s.obs i ω-t) 0 →
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-t) b 0 ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-m) a 0) :
    a = empiricalMean s id n ω-sampleMin s n ω := by
  have hmin := heldPhysical_min hn (by norm_num : (-1:ℝ)<0) s ω ha hm
  let y (i : Fin n) := s.obs i ω-m
  let S := ∑ i, y i
  have he (t : ℝ) : UnivariateML.GPD.logLik y t 0 = -(n:ℝ)*Real.log t-S/t := by
    unfold UnivariateML.GPD.logLik
    simp only [UnivariateML.GPD.logDensity,UnivariateML.GPD.logRatio,ite_true,
      zero_add,add_zero,one_mul,Finset.sum_sub_distrib,Finset.sum_const,
      Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,← Finset.sum_div,S]
    ring
  have hloc : IsLocalMax (fun t : ℝ ↦ -(n:ℝ)*Real.log t-S/t) a := by
    filter_upwards [Ioi_mem_nhds ha.1] with t ht
    have hd : t ∈ UnivariateML.GPD.scaleDomain y 0 :=
      ⟨ht,fun i ↦ ⟨(ha.2 i).1,by simpa using ht⟩⟩
    have h := hm m t hd
    change UnivariateML.GPD.logLik y t 0 ≤ UnivariateML.GPD.logLik y a 0 at h
    rwa [he,he] at h
  have hd : HasDerivAt (fun t : ℝ ↦ -(n:ℝ)*Real.log t-S/t) (-(n:ℝ)/a+S/a^2) a := by
    convert ((Real.hasDerivAt_log ha.1.ne').const_mul (-(n:ℝ))).sub
      ((hasDerivAt_inv ha.1.ne').const_mul S) using 1
    · funext t; simp [div_eq_mul_inv]
    · simp [div_eq_mul_inv]
  have h := hloc.hasDerivAt_eq_zero hd
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  change a=(n:ℝ)⁻¹*∑ i ∈ Finset.range n,s.obs i ω-sampleMin s n ω
  rw [← Fin.sum_univ_eq_sum_range]
  have hs : S=(∑ i : Fin n,s.obs i ω)-(n:ℝ)*m := by
    simp [S,y,Finset.sum_sub_distrib]
  rw [← hmin]
  field_simp [ha.1.ne'] at h
  field_simp
  nlinarith only [h,hs]

private theorem exp_gap_independent {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {n : ℕ} (hn : 0<n) :
    (fun ω ↦ (n:ℝ)*sampleMin s n ω) ⟂ᵢ[P]
      rootNError (exponentialGapMean s) a⁻¹ n := by
  let K (x : Fin n→ℝ) := (n:ℝ)⁻¹*∑ i,x i-UnivariateML.Endpoint.sampleMin hn x
  have hM : Measurable (UnivariateML.Endpoint.sampleMin hn : (Fin n→ℝ)→ℝ) := by
    apply measurable_of_Ioi
    intro t
    have he : (UnivariateML.Endpoint.sampleMin hn : (Fin n→ℝ)→ℝ) ⁻¹' Ioi t =
      ⋂ i : Fin n, (fun x : Fin n→ℝ ↦ x i) ⁻¹' Ioi t := by
      ext x
      simp [UnivariateML.Endpoint.sampleMin,Finset.lt_min'_iff]
    rw [he]
    exact MeasurableSet.iInter fun i ↦ (measurable_pi_apply i) measurableSet_Ioi
  have hK : Measurable K := by dsimp [K]; fun_prop
  have hshift (x : Fin n→ℝ) (z : ℝ) : K (fun i ↦ z+x i)=K x := by
    have he : UnivariateML.Endpoint.sampleMin hn (fun i ↦ z+x i) =
        z+UnivariateML.Endpoint.sampleMin hn x := by
      refine eq_of_forall_lt_iff fun t ↦ ?_
      have H (y : Fin n→ℝ) (u : ℝ) : u<UnivariateML.Endpoint.sampleMin hn y ↔ ∀ i,u<y i := by
        simp [UnivariateML.Endpoint.sampleMin,Finset.lt_min'_iff]
      rw [H,← sub_lt_iff_lt_add',H]
      constructor <;> intro h i <;> have hi := h i <;> linarith
    dsimp [K]
    rw [he,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    field_simp
    <;> ring
  have hi := (exponential_indep_min_stat ha s hn K hK hshift).comp
    (φ:=fun x ↦ (n:ℝ)*x) (ψ:=fun x ↦ Real.sqrt n*(x-a⁻¹)) (by fun_prop) (by fun_prop)
  apply hi.congr (ae_of_all _ fun _ ↦ rfl)
  exact ae_of_all _ fun ω ↦ by
    simp only [K,Function.comp_apply,rootNError,exponentialGapMean,empiricalMean,smul_eq_mul,
      id_eq,sampleMin_eq_fin s hn]
    rw [← Fin.sum_univ_eq_sum_range]

/-- Exponential member: the actual free threshold and scale estimators
have independent n and square-root n limits.  Location is normalized to zero. -/
theorem heldZero_physical_limit {σ : ℝ} (hs : 0<σ)
    (s : IIDSample P (expMeasure (1/σ))) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s 0 M A) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,
        rootNError A.estimate σ n ω)) atTop id (fun _ ↦ P)
      ((expMeasure (1/σ)).prod (gaussianReal 0 (σ^2).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
  have hj := independent_real_joint (exponential_min_limit (one_div_pos.mpr hs) s)
    (exponential_gap_mean_limit (one_div_pos.mpr hs) s)
    (by filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
        exact exp_gap_independent (one_div_pos.mpr hs) s hn)
  have he : (1/σ:ℝ)⁻¹=σ := by field_simp
  have he' : ((1/σ:ℝ)^2)⁻¹=σ^2 := by field_simp
  rw [he,he'] at hj
  apply limit_of_sub_tendstoInMeasure hj
    (fun n ↦ ((M.measurable_estimate n).const_mul (n:ℝ)).aemeasurable.prodMk
      (((A.measurable_estimate n).sub_const σ).const_mul _).aemeasurable)
  unfold HeldPhysicalFits at hf
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro ω hw
  by_contra hg
  obtain ⟨ha,hm⟩ := not_not.mp hg
  have hmin := heldPhysical_min hn (by norm_num : (-1:ℝ)<0) s ω ha hm
  have hA := zeroScale_eq hn s ω ha hm
  change ε≤‖((n:ℝ)*M.estimate n ω,rootNError A.estimate σ n ω)-
    ((n:ℝ)*sampleMin s n ω,rootNError (exponentialGapMean s) σ n ω)-0‖ at hw
  have hE : rootNError A.estimate σ n ω=rootNError (exponentialGapMean s) σ n ω := by
    unfold rootNError exponentialGapMean
    rw [hA]
  rw [hmin,hE,sub_self,sub_zero,norm_zero] at hw
  exact hε.not_ge hw


/-- Exact equality of the positive GPD truth and its Pareto II chart. -/
theorem positiveLaw_eq_pareto2 {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ) :
    positiveLaw (ξ*β) ξ = pareto2Law 0 β (1/ξ) := by
  unfold positiveLaw
  let p : ℝ×ℝ := (1/ξ,ξ/(ξ*β))
  have hp : p∈Lomax.domain := ⟨one_div_pos.mpr hξ,by change 0<ξ/(ξ*β); positivity⟩
  let f := fun y : ℝ ↦ β*(Real.exp y-1)
  have he : (Lomax.law p).map (f ∘ Lomax.chart p)=Lomax.law p := by
    calc
      _ = (Lomax.law p).map id := by
        apply Measure.map_congr
        filter_upwards [Lomax.law_support p] with x hx
        unfold f Lomax.chart p
        simp only [Function.comp_apply,id_eq,Prod.snd]
        rw [Real.exp_log (by positivity : 0<1+ξ/(ξ*β)*x)]
        field_simp
        <;> ring
      _ = _ := Measure.map_id
  rw [← Measure.map_map (by fun_prop : Measurable f) (Lomax.measurable_chart p),
    Lomax.map_chart_law hp] at he
  simpa only [pareto2Law,zero_add] using he.symm

/-- Shifted physical GPD exponential member. -/
noncomputable def shiftedExponentialLaw (μ σ : ℝ) : Measure ℝ :=
  (expMeasure (1/σ)).map (fun x ↦ μ+x)

noncomputable def centeredExpSample {μ σ : ℝ} (s : IIDSample P (shiftedExponentialLaw μ σ)) :
    IIDSample P (expMeasure (1/σ)) where
  obs i ω := s.obs i ω-μ
  independent := s.independent.comp (fun _ x ↦ x-μ) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun x : ℝ ↦ x-μ) (expMeasure (1/σ)) (shiftedExponentialLaw μ σ) from
    ⟨by fun_prop,by
      unfold shiftedExponentialLaw
      rw [Measure.map_map (by fun_prop) (by fun_prop)]
      have h : (fun x : ℝ ↦ x-μ) ∘ (fun x ↦ μ+x) = id := by funext x; simp
      rw [h,Measure.map_id]⟩).comp (s.law i)

noncomputable def centeredThreshold (μ : ℝ) (M : EstimatorSequence Ω ℝ) : EstimatorSequence Ω ℝ where
  estimate n ω := M.estimate n ω-μ
  measurable_estimate n := (M.measurable_estimate n).sub_const μ

theorem centeredExp_fit {μ σ : ℝ} (s : IIDSample P (shiftedExponentialLaw μ σ))
    (M A : EstimatorSequence Ω ℝ) (hf : HeldPhysicalFits s 0 M A) :
    HeldPhysicalFits (centeredExpSample s) 0 (centeredThreshold μ M) A := by
  unfold HeldPhysicalFits at *
  apply hf.congr
  intro n
  congr 1
  ext ω
  simp only [Set.mem_ofPred_eq,not_iff_not]
  have h (t : ℝ) : (fun i : Fin n ↦ (centeredExpSample s).obs i ω-t) =
    fun i : Fin n ↦ s.obs i ω-(t+μ) := by
    funext i; change s.obs i ω-μ-t=s.obs i ω-(t+μ); ring
  have h' : (fun i : Fin n ↦ (centeredExpSample s).obs i ω-(centeredThreshold μ M).estimate n ω)=
    fun i : Fin n ↦ s.obs i ω-M.estimate n ω := by
    funext i; change s.obs i ω-μ-(M.estimate n ω-μ)=_; ring
  rw [h']
  constructor
  · rintro ⟨ha,hm⟩
    refine ⟨ha,fun t b hb ↦ ?_⟩
    rw [h] at hb ⊢
    exact hm _ _ hb
  · rintro ⟨ha,hm⟩
    refine ⟨ha,fun t b hb ↦ ?_⟩
    have he := h (t-μ)
    rw [sub_add_cancel] at he
    rw [← he] at hb ⊢
    exact hm _ _ hb

theorem heldZero_shifted_limit {μ σ : ℝ} (hs : 0<σ)
    (s : IIDSample P (shiftedExponentialLaw μ σ)) (M A : EstimatorSequence Ω ℝ)
    (hf : HeldPhysicalFits s 0 M A) :
    let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hs)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*(M.estimate n ω-μ),
        rootNError A.estimate σ n ω)) atTop id (fun _ ↦ P)
      ((expMeasure (1/σ)).prod (gaussianReal 0 (σ^2).toNNReal)) := by
  exact heldZero_physical_limit hs (centeredExpSample s) (centeredThreshold μ M) A
    (centeredExp_fit s M A hf)

end Asymptotics.Endpoint.GPDJoint
end
