module

public import Asymptotics.Families.GPDHeldScaleEdge
public import Asymptotics.Inference.Pivot
import all Asymptotics.Families.GPDHeldScaleEdge
public import Asymptotics.Families.GPDHeldNonnegativeJoint
import all UnivariateML.Family.Base7bGPD
import all UnivariateML.Family.Endpoint
import all Asymptotics.Threshold.Extreme

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Endpoint.GPDJoint
open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {Q : Measure ℝ} [IsProbabilityMeasure Q]

/-- A deterministic exact profile for held scale. Unlike the unrestricted
scale problem, the optimizer exists at every nonempty sample. Whenever
the span exceeds the held scale, the uniform member is infeasible and
every global maximizer has threshold equal to the minimum. -/
theorem heldScale_min_profile {n : ℕ} (hn : 0<n) {σ : ℝ} (hs : 0<σ)
    (s : IIDSample P Q) (ω : Ω)
    (hspan : σ<sampleMax s n ω-sampleMin s n ω)
    {m ξ : ℝ}
    (hf : ξ∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-m) σ)
    (hm : ∀ t η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-t) σ →
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-t) σ η ≤
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-m) σ ξ) :
    m=sampleMin s n ω ∧ -1<ξ ∧
      ξ∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ ∧
      ∀ η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ →
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ η ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ ξ := by
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
  obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn x).2
  have hmin : ∀ k, x i≤x k := fun k ↦ hi ▸ (UnivariateML.Endpoint.min_spec hn x).1 k
  have hmax : ∀ k, x k≤x j := fun k ↦ hj ▸ (UnivariateML.Endpoint.max_spec hn x).1 k
  have hspan' : σ<x j-x i := by
    rw [hi,hj]
    rwa [sampleMin_eq_fin s hn,sampleMax_eq_fin s hn] at hspan
  have H := (UnivariateML.Base7bGPD.held_scale_uniqueness hn x hs hmin hmax).2 hspan'
  have hfit := H.2 (m,ξ) hf (fun p hp ↦ hm p.1 p.2 hp)
  have hloc : m=sampleMin s n ω := by
    rw [sampleMin_eq_fin s hn,← hi]
    exact hfit.1
  subst m
  exact ⟨rfl,hfit.2,hf,fun η hη ↦ hm _ η hη⟩

/-- Both tails with positive mass are hit eventually almost surely. This
gives a whole-sample exact profile event, not only pointwise feasibility. -/
theorem heldScale_span_eventually (s : IIDSample P Q) {A B σ : ℝ}
    (hA : 0<Q.real (Iic A)) (hB : 0<Q.real (Ici B)) (hgap : σ<B-A) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, σ<sampleMax s n ω-sampleMin s n ω := by
  let f := (Iic A).indicator (fun _ : ℝ ↦ (1:ℝ))
  let g := (Ici B).indicator (fun _ : ℝ ↦ (1:ℝ))
  have hfm : Measurable f := measurable_const.indicator measurableSet_Iic
  have hgm : Measurable g := measurable_const.indicator measurableSet_Ici
  have hfi : Integrable f Q := (integrable_const _).indicator measurableSet_Iic
  have hgi : Integrable g Q := (integrable_const _).indicator measurableSet_Ici
  have hF := s.empiricalMean_tendsto_ae hfm hfi
  have hG := s.empiricalMean_tendsto_ae hgm hgi
  have hμf : ∫ x,f x ∂Q=Q.real (Iic A) := by
    unfold f
    rw [integral_indicator measurableSet_Iic,setIntegral_const,smul_eq_mul,mul_one]
  have hμg : ∫ x,g x ∂Q=Q.real (Ici B) := by
    unfold g
    rw [integral_indicator measurableSet_Ici,setIntegral_const,smul_eq_mul,mul_one]
  rw [hμf] at hF
  rw [hμg] at hG
  filter_upwards [hF,hG] with ω hwF hwG
  filter_upwards [hwF.eventually (Ioi_mem_nhds hA),hwG.eventually (Ioi_mem_nhds hB),
    eventually_gt_atTop (0:ℕ)] with n hnF hnG hn
  have hlo : sampleMin s n ω≤A := by
    by_contra! hfail
    have hh : ∀ i<n,A<s.obs i ω := (lt_sampleMin_iff s hn ω A).mp hfail
    have hzero : empiricalMean s f n ω=0 := by
      unfold empiricalMean
      rw [Finset.sum_eq_zero]
      · simp
      · intro i hi
        simp [f,not_le.mpr (hh i (Finset.mem_range.mp hi))]
    rw [hzero] at hnF
    exact (lt_irrefl _ hnF)
  have hhi : B≤sampleMax s n ω := by
    by_contra! hfail
    have hh := (sampleMax_lt_iff s hn ω B).mp hfail
    have hzero : empiricalMean s g n ω=0 := by
      unfold empiricalMean
      rw [Finset.sum_eq_zero]
      · simp
      · intro i hi
        simp [g,not_le.mpr (hh i (Finset.mem_range.mp hi))]
    rw [hzero] at hnG
    exact (lt_irrefl _ hnG)
  linarith only [hlo,hhi,hgap]

/-- Whole-domain held-scale likelihood fits, including all shape competitors. -/
def HeldScaleThresholdFits (s : IIDSample P Q) (σ : ℝ)
    (M X : EstimatorSequence Ω ℝ) : Prop :=
  ∀ n>0, ∀ᵐ ω ∂P,
    X.estimate n ω∈UnivariateML.LocScaleGPD.shapeDomain
      (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) σ ∧
    ∀ t η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-t) σ →
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-t) σ η ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) σ (X.estimate n ω)

/-- Almost-sure eventual random-centering profile. -/
theorem heldScale_random_profile {σ A B : ℝ} (hs : 0<σ)
    (s : IIDSample P Q) (hA : 0<Q.real (Iic A)) (hB : 0<Q.real (Ici B))
    (hgap : σ<B-A) (M X : EstimatorSequence Ω ℝ)
    (hf : HeldScaleThresholdFits s σ M X) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      M.estimate n ω=sampleMin s n ω ∧ -1<X.estimate n ω ∧
      X.estimate n ω∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ ∧
      ∀ η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ →
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ η ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) σ (X.estimate n ω) := by
  have hfit : ∀ᵐ ω ∂P, ∀ n>0,
    X.estimate n ω∈UnivariateML.LocScaleGPD.shapeDomain
      (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) σ ∧
    ∀ t η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-t) σ →
      UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-t) σ η ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-M.estimate n ω) σ (X.estimate n ω) := by
    apply ae_all_iff.mpr
    intro n
    by_cases hn : 0<n
    · filter_upwards [hf n hn] with ω h
      exact fun _ ↦ h
    · exact ae_of_all _ fun ω h ↦ (hn h).elim
  filter_upwards [hfit,heldScale_span_eventually s hA hB hgap] with ω hfit hspan
  filter_upwards [hspan,eventually_gt_atTop (0:ℕ)] with n hn hn0
  exact heldScale_min_profile hn0 hs s ω hn (hfit n hn0).1 (hfit n hn0).2


/-- Shifting the threshold by m and shifting the endpoint by the same
amount leaves every endpoint-distance unchanged. The remaining score
correction involves only a nonsingular log term and the reciprocal sum. -/
theorem heldScale_shift_logRatio {n : ℕ} (x : Fin n→ℝ) {m b : ℝ}
    (hb : 0<b) (hbm : 0<b-m) (hf : ∀ i,x i<b) :
    logRatioSum (fun i ↦ x i-m) (b-m) =
      logRatioSum x b+(n:ℝ)*(Real.log b-Real.log (b-m)) := by
  unfold logRatioSum
  have he (i : Fin n) : Real.log ((b-m-(x i-m))/(b-m)) =
      Real.log ((b-x i)/b)+(Real.log b-Real.log (b-m)) := by
    rw [show b-m-(x i-m)=b-x i by ring,
      Real.log_div (sub_pos.mpr (hf i)).ne' hbm.ne',
      Real.log_div (sub_pos.mpr (hf i)).ne' hb.ne']
    ring
  simp_rw [he,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]

theorem heldScale_shift_inverseRatio {n : ℕ} (x : Fin n→ℝ) {m b : ℝ} :
    inverseRatioSum (fun i ↦ x i-m) (b-m) =
      inverseRatioSum x b-m*∑ i,(b-x i)⁻¹ := by
  unfold inverseRatioSum
  have he (i : Fin n) : (x i-m)/(b-m-(x i-m)) =
      x i/(b-x i)-m*(b-x i)⁻¹ := by
    rw [show b-m-(x i-m)=b-x i by ring,sub_div]; rfl
  simp_rw [he,Finset.sum_sub_distrib,Finset.mul_sum]

/-- Exact centered width score in the original data coordinates.
The random centering must be included in the shape coefficient α(b-m)
as well as in the denominator normalization. -/
theorem heldScale_shift_score {n : ℕ} (x : Fin n→ℝ) {α b m : ℝ}
    (hb : 0<b) (hbm : 0<b-m) (hf : ∀ i,x i<b) :
    (α*(b-m)-1)*inverseRatioSum (fun i ↦ x i-m) (b-m)+
      α*(b-m)*logRatioSum (fun i ↦ x i-m) (b-m) =
      (α*b-1)*inverseRatioSum x b+α*b*logRatioSum x b
      -α*m*(inverseRatioSum x b+logRatioSum x b)
      -(α*(b-m)-1)*m*(∑ i,(b-x i)⁻¹)
      +α*(b-m)*(n:ℝ)*(Real.log b-Real.log (b-m)) := by
  rw [heldScale_shift_inverseRatio,heldScale_shift_logRatio _ hb hbm hf]
  ring


/-- The negative-shape normalized truth has span eventually larger than
the held scale 1/alpha, for every alpha>1. -/
theorem heldScale_negative_profile_ae {α : ℝ} (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hf : HeldScaleThresholdFits s (1/α) M X) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop,
      M.estimate n ω=sampleMin s n ω ∧ -1<X.estimate n ω ∧
      X.estimate n ω∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (1/α) ∧
      ∀ η, η∈UnivariateML.LocScaleGPD.shapeDomain (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (1/α) →
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (1/α) η ≤
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (1/α) (X.estimate n ω) := by
  let := powerBetaLaw_probability (show 0<α by linarith)
  have hscale : 0<1/α := one_div_pos.mpr (by linarith)
  have hscale' : 1/α<1 := (div_lt_iff₀ (show 0<α by linarith)).mpr (by simpa)
  let A := (1-1/α)/4
  let B := 1-A
  have hA : 0<A := by dsimp [A]; linarith
  have hA1 : A<1 := by dsimp [A]; linarith
  have hB : 0<B := by dsimp [B]; linarith
  have hB1 : B<1 := by dsimp [B]; linarith
  have hAμ : 0<(powerBetaLaw α).real (Iic A) := by
    rw [← cdf_eq_real,lower_tail_cdf hα hA hA1,sub_pos]
    simpa using Real.rpow_lt_rpow (show 0≤1-A by linarith) (show 1-A<1 by linarith) (show 0<α by linarith)
  have hBμ : 0<(powerBetaLaw α).real (Ioi B) := by
    rw [← compl_Iic,probReal_compl_eq_one_sub measurableSet_Iic,← cdf_eq_real,
      lower_tail_cdf hα hB hB1]
    rw [sub_sub_cancel]
    exact Real.rpow_pos_of_pos (by linarith) _
  exact heldScale_random_profile hscale s hAμ
    (hBμ.trans_le (measureReal_mono Ioi_subset_Ici_self))
    (by dsimp [B,A]; linarith) M X hf

/-- Actual threshold limit in every nonuniform negative-shape regime,
including the two nonregular upper-edge cases. -/
theorem heldScale_negative_threshold_limit {α : ℝ} (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hf : HeldScaleThresholdFits s (1/α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω)
      atTop id (fun _ ↦ P) (expMeasure α) := by
  let := powerBetaLaw_probability (show 0<α by linarith)
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  have H := sample_min_limit hα s
  have hm (n : ℕ) : AEMeasurable (fun ω ↦ (n:ℝ)*M.estimate n ω) P :=
    ((M.measurable_estimate n).const_mul _).aemeasurable
  apply limit_of_sub_tendstoInMeasure H hm
  apply tendstoInMeasure_of_tendsto_ae
    (fun n ↦ ((hm n).sub (H.forall_aemeasurable n)).aestronglyMeasurable)
  filter_upwards [heldScale_negative_profile_ae hα s M X hf] with ω h
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  simp only [Pi.sub_apply,hn.1,sub_self]


/-- The finite fixed-scale shape profile has strictly ordered divided
differences after a positive rescaling. This is the global single-crossing
comparison behind the existence-library uniqueness result. -/
theorem heldScale_shape_divided_difference {n : ℕ} (y : Fin n→ℝ) {σ : ℝ} (hs : 0<σ)
    {j : Fin n} (hj : σ<y j) {a b c : ℝ} (hab : a<b) (hbc : b<c)
    (ha : a∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hb : b∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hc : c∈UnivariateML.LocScaleGPD.shapeDomain y σ) :
    (UnivariateML.GPD.logLik y σ c-UnivariateML.GPD.logLik y σ b)/(c-b) <
      ((1+a)/(1+c))*((UnivariateML.GPD.logLik y σ b-UnivariateML.GPD.logLik y σ a)/(b-a)) := by
  have hnu {v : ℝ} (hv : v ∈ UnivariateML.LocScaleGPD.shapeDomain y σ) : v ≠ -1 := by
    intro e
    have H := (hv.2.2 j).2
    rw [e] at H
    simp at H
    linarith
  have support {v : ℝ} (hv : v ∈ UnivariateML.LocScaleGPD.shapeDomain y σ) (i : Fin n) :
      0 < 1 + v * (y i / σ) := UnivariateML.Base7bGPD.normalized_support hs (by
    simpa only [ite_eq_right (hnu hv)] using (hv.2.2 i).2)
  have hz (i : Fin n) : 0 ≤ y i / σ := div_nonneg (ha.2.2 i).1 hs.le
  have hcp : 0<1+c := by linarith [ha.1,hab,hbc]
  let J (r t : ℝ) := ∑ i, ∫ z in (0 : ℝ)..(y i / σ), UnivariateML.Base7bGPD.kernel r t z
  have hsum {r t : ℝ} (hr : r ∈ UnivariateML.LocScaleGPD.shapeDomain y σ)
      (ht : t ∈ UnivariateML.LocScaleGPD.shapeDomain y σ) :
      UnivariateML.GPD.logLik y σ t-UnivariateML.GPD.logLik y σ r=(t-r)*J r t := by
    unfold UnivariateML.GPD.logLik J
    rw [← Finset.sum_sub_distrib, Finset.mul_sum]
    exact Finset.sum_congr rfl fun i _ ↦
      UnivariateML.Base7bGPD.density_difference (hz i) (support hr i) (support ht i)
  rw [hsum hb hc,hsum ha hb,mul_comm (c-b),mul_div_cancel_right₀ _ (sub_ne_zero.mpr hbc.ne'),
    mul_comm (b-a),mul_div_cancel_right₀ _ (sub_ne_zero.mpr hab.ne')]
  unfold J
  rw [Finset.mul_sum]
  apply Finset.sum_lt_sum
  · intro i _
    exact (UnivariateML.Base7bGPD.kernel_comparison (hab.trans hbc)
      (hz i) (support ha i) (support hb i) (support hc i) hcp).1
  · exact ⟨j,Finset.mem_univ _,(UnivariateML.Base7bGPD.kernel_comparison (hab.trans hbc)
      (hz j) (support ha j) (support hb j) (support hc j) hcp).2 ((lt_div_iff₀ hs).mpr (by simpa using hj))⟩

/-- Two finite profile evaluations bracket the exact global held-scale
shape maximizer, with no concavity or consistency assumption. -/
theorem heldScale_shape_bracket {n : ℕ} (y : Fin n→ℝ) {σ : ℝ} (hs : 0<σ)
    {j : Fin n} (hj : σ<y j) {a b ξ : ℝ} (hab : a<b)
    (ha : a∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hb : b∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hξ : ξ∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hm : IsMaxOn (UnivariateML.GPD.logLik y σ) (UnivariateML.LocScaleGPD.shapeDomain y σ) ξ) :
    (UnivariateML.GPD.logLik y σ a < UnivariateML.GPD.logLik y σ b → a<ξ) ∧
    (UnivariateML.GPD.logLik y σ b < UnivariateML.GPD.logLik y σ a → ξ<b) := by
  have hpos (v : ℝ) (hv : v∈UnivariateML.LocScaleGPD.shapeDomain y σ) : 0<1+v := by
    have hne : v≠-1 := by
      intro e
      have H := (hv.2.2 j).2
      rw [e] at H
      simp at H
      linarith
    linarith [lt_of_le_of_ne hv.1 (Ne.symm hne)]
  constructor
  · intro h
    by_contra! hn
    rcases hn.eq_or_lt with he|he
    · rw [he] at hm
      exact h.not_ge (hm hb)
    · have H := heldScale_shape_divided_difference y hs hj he hab hξ ha hb
      have hp := div_pos (sub_pos.mpr h) (sub_pos.mpr hab)
      have hn : (UnivariateML.GPD.logLik y σ a-UnivariateML.GPD.logLik y σ ξ)/(a-ξ)≤0 :=
        div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hm ha)) (sub_nonneg.mpr he.le)
      exact hp.not_ge (H.le.trans (mul_nonpos_of_nonneg_of_nonpos
        (div_pos (hpos _ hξ) (hpos _ hb)).le hn))
  · intro h
    by_contra! hn
    rcases hn.eq_or_lt with he|he
    · rw [← he] at hm
      exact h.not_ge (hm ha)
    · have H := heldScale_shape_divided_difference y hs hj hab he ha hb hξ
      have hneg := div_neg_of_neg_of_pos (sub_neg.mpr h) (sub_pos.mpr hab)
      have hnon : 0≤(UnivariateML.GPD.logLik y σ ξ-UnivariateML.GPD.logLik y σ b)/(ξ-b) :=
        div_nonneg (sub_nonneg.mpr (hm hb)) (sub_nonneg.mpr he.le)
      exact (not_lt_of_ge hnon) (H.trans (mul_neg_of_pos_of_neg
        (div_pos (hpos _ ha) (hpos _ hξ)) hneg))


/-- Any strictly signed derivative at a feasible nonuniform shape
determines which side contains the global optimum. This follows from
the divided-difference bracket, not ordinary concavity. -/
theorem heldScale_shape_derivative_bracket {n : ℕ} (y : Fin n→ℝ) {σ : ℝ} (hs : 0<σ)
    {j : Fin n} (hj : σ<y j) {t ξ D : ℝ}
    (ht : t∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hξ : ξ∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hm : IsMaxOn (UnivariateML.GPD.logLik y σ) (UnivariateML.LocScaleGPD.shapeDomain y σ) ξ)
    (hd : HasDerivAt (UnivariateML.GPD.logLik y σ) D t) :
    (0<D → t<ξ) ∧ (D<0 → ξ<t) := by
  let S := UnivariateML.LocScaleGPD.shapeDomain y σ
  let L := UnivariateML.GPD.logLik y σ
  have htne : t≠-1 := by
    intro e
    have H := (ht.2.2 j).2
    rw [e] at H
    simp at H
    linarith
  have ht1 : -1<t := lt_of_le_of_ne ht.1 htne.symm
  have hS : S∈𝓝 t := by
    have hpos (i : Fin n) : 0<σ+t*y i := by
      simpa only [ite_eq_right htne] using (ht.2.2 i).2
    have hh : ∀ᶠ v in 𝓝 t, ∀ i : Fin n, 0<σ+v*y i := by
      apply eventually_all.mpr
      intro i
      exact (show ContinuousAt (fun v : ℝ ↦ σ+v*y i) t by fun_prop).eventually
        (Ioi_mem_nhds (hpos i))
    filter_upwards [Ioi_mem_nhds ht1,hh] with v hv huv
    exact ⟨hv.le,hs,fun i ↦ ⟨(ht.2.2 i).1,by rw [if_neg hv.ne']; exact huv i⟩⟩
  constructor
  · intro hD
    have H := hd.tendsto_slope.mono_left (nhdsGT_le_nhdsNE t)
    have he := H.eventually (Ioi_mem_nhds hD)
    have hV : ∀ᶠ v in 𝓝[>] t, v∈Ioi t := self_mem_nhdsWithin
    obtain ⟨v,hv,hvS,hsl⟩ := (hV.and
      ((eventually_nhdsWithin_of_eventually_nhds hS).and he)).exists
    have hlt : L t<L v := by
      change 0<slope L t v at hsl
      rw [slope_def_field] at hsl
      exact sub_pos.mp ((div_pos_iff.mp hsl).resolve_right (fun h ↦ (sub_pos.mpr hv).not_gt h.2) |>.1)
    exact (heldScale_shape_bracket y hs hj hv ht hvS hξ hm).1 hlt
  · intro hD
    have H := hd.tendsto_slope.mono_left (nhdsLT_le_nhdsNE t)
    have he := H.eventually (Iio_mem_nhds hD)
    have hV : ∀ᶠ v in 𝓝[<] t, v∈Iio t := self_mem_nhdsWithin
    obtain ⟨v,hv,hvS,hsl⟩ := (hV.and
      ((eventually_nhdsWithin_of_eventually_nhds hS).and he)).exists
    have hv' : v<t := hv
    have hlt : L t<L v := by
      change slope L t v<0 at hsl
      rw [slope_def_field] at hsl
      have h := (div_neg_iff.mp hsl).resolve_right (fun h ↦ (sub_neg.mpr hv').not_gt h.2)
      exact sub_pos.mp h.1
    exact (heldScale_shape_bracket y hs hj hv' hvS ht hξ hm).2 hlt


/-- The reported shape score at a negative shape is a positive factor
times the held-scale width score. This is valid for zero excesses too. -/
theorem heldScale_shape_deriv_negative {n : ℕ} (y : Fin n→ℝ) {α b : ℝ}
    (hα : 0<α) (hb : 0<b) (hf : ∀ i,y i<b) :
    HasDerivAt (UnivariateML.GPD.logLik y (1/α))
      (α*b*((α*b-1)*inverseRatioSum y b+α*b*logRatioSum y b)) (-1/(α*b)) := by
  let t := -1/(α*b)
  have ht : t≠0 := div_ne_zero (by norm_num) (mul_ne_zero hα.ne' hb.ne')
  have he (i : Fin n) : 1+t*(y i/(1/α))=(b-y i)/b := by
    dsimp [t]
    field_simp
    ring
  have hp (i : Fin n) : 0<1+t*(y i/(1/α)) := by rw [he]; exact div_pos (sub_pos.mpr (hf i)) hb
  have hterm (i : Fin n) :
      HasDerivAt (fun v ↦ UnivariateML.GPD.logDensity (1/α) v (y i))
        (α*b*((α*b-1)*(y i/(b-y i))+α*b*Real.log ((b-y i)/b))) t := by
    let z := y i/(1/α)
    have h1 : HasDerivAt (fun v : ℝ ↦ 1+v*z) z t := by
      simpa using (((hasDerivAt_id t).mul_const z).const_add 1)
    have hlog := h1.log (hp i).ne'
    have hInv := (hasDerivAt_inv ht).const_add 1
    have h := ((hInv.mul hlog).neg.const_add (-Real.log (1/α)))
    have hEq : (fun v ↦ UnivariateML.GPD.logDensity (1/α) v (y i)) =ᶠ[𝓝 t]
      fun v ↦ -Real.log (1/α)+ -((1+v⁻¹)*Real.log (1+v*z)) := by
      filter_upwards [isOpen_ne.mem_nhds ht] with v hv
      unfold UnivariateML.GPD.logDensity UnivariateML.GPD.logRatio
      rw [ite_eq_right hv]
      dsimp [z]
      field_simp
      ring
    have H := h.congr_of_eventuallyEq hEq
    convert H using 1
    dsimp [z]
    rw [he]
    dsimp [t]
    field_simp [hα.ne',hb.ne',(sub_pos.mpr (hf i)).ne']
    ring
  have hsum := HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hterm i)
  unfold UnivariateML.GPD.logLik inverseRatioSum logRatioSum
  convert hsum using 1 <;> simp only [Finset.mul_sum,← Finset.sum_add_distrib]

theorem heldScale_score_discrepancy {n : ℕ} (x : Fin n→ℝ) {α b C : ℝ}
    (hα : 1<α) (hC : 0≤C)
    (hb : |b-1| ≤1/2) (hβ : 1<α*b)
    (hx : ∀ i,0≤x i ∧ x i<1) (hf : ∀ i,x i<b)
    (hV : (∑ i,(1-x i)⁻¹)≤C*(n:ℝ)) :
    let K := 10*(α+1)*(1+C+(α-1)⁻¹)
    |endpointScore α x b-((α*b-1)*inverseRatioSum x b+α*b*logRatioSum x b)| ≤K*|b-1| *(|endpointScore α x b|+(n:ℝ))+
      2*α*|logRatioSum x 1+(n:ℝ)/α| := by
  let K := 10*(α+1)*(1+C+(α-1)⁻¹)
  let S := inverseRatioSum x b
  let E := endpointScore α x b
  let W := (α*b-1)*inverseRatioSum x b+α*b*logRatioSum x b
  let Z := logRatioSum x 1+(n:ℝ)/α
  let β := α*b
  have hb0 : 0<b := by linarith [(abs_le.mp hb).1]
  have hα0 : 0<α := by linarith
  have hβ0 : 0<β := by dsimp [β]; positivity
  have hβhi : β≤2*α := by
    dsimp [β]
    nlinarith [mul_le_mul_of_nonneg_left (show b≤2 by linarith [(abs_le.mp hb).2]) hα0.le]
  have hK : 0<K := by dsimp [K]; positivity
  have hS : 0≤S := Finset.sum_nonneg (fun i _ ↦ div_nonneg (hx i).1 (sub_pos.mpr (hf i)).le)
  have hE : E=(α-1)*S-(n:ℝ) := rfl
  have hSbound : S≤(|E|+(n:ℝ))/(α-1) := by
    apply (le_div_iff₀ (sub_pos.mpr hα)).mpr
    linarith [le_abs_self E]
  have hsum : (∑ i,(b-x i)⁻¹)=(S+n)/b := by
    apply (eq_div_iff hb0.ne').mpr
    have he (i : Fin n) : (b-x i)⁻¹*b=x i/(b-x i)+1 := by
      field_simp [(sub_pos.mpr (hf i)).ne']; ring
    rw [Finset.sum_mul]
    simp_rw [he,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,mul_one]
    rfl
  have hbinv : b⁻¹≤2 := by
    rw [inv_eq_one_div]
    exact (div_le_iff₀ hb0).mpr (by linarith [(abs_le.mp hb).1])
  have hsum' : (∑ i,(b-x i)⁻¹)≤2*(S+n) := by
    rw [hsum,div_eq_mul_inv]
    nlinarith [mul_le_mul_of_nonneg_left hbinv (show 0≤S+(n:ℝ) by positivity)]
  have hL : |logRatioSum x b-logRatioSum x 1| ≤ |b-1| *(2*S+(C+5)*(n:ℝ)) := by
    apply (logRatioSum_diff_bound x hb0 hf (fun i ↦ (hx i).2)).trans
    apply mul_le_mul_of_nonneg_left _ (abs_nonneg _)
    nlinarith [mul_le_mul_of_nonneg_left hbinv (Nat.cast_nonneg n : 0≤(n:ℝ))]
  have he : E-W= -α*(b-1)*S-β*(logRatioSum x b-logRatioSum x 1)+(n:ℝ)*(b-1)-β*Z := by
    dsimp [β,Z] at *
    dsimp [W,S]
    have hh : α*b*((n:ℝ)/α)=b*n := by field_simp
    rw [hE]
    nlinarith only [hh]
  have hbound : |E-W| ≤α*|b-1| *S+β*|logRatioSum x b-logRatioSum x 1|+
      (n:ℝ)*|b-1|+β*|Z| := by
    rw [he]
    calc
      _ ≤ |-α*(b-1)*S-β*(logRatioSum x b-logRatioSum x 1)+(n:ℝ)*(b-1)|+|β*Z| := abs_sub _ _
      _ ≤ (|-α*(b-1)*S-β*(logRatioSum x b-logRatioSum x 1)|+|(n:ℝ)*(b-1)|)+|β*Z| :=
        add_le_add_left (abs_add_le _ _) _
      _ ≤ _ := by
        have hh := abs_sub (-α*(b-1)*S) (β*(logRatioSum x b-logRatioSum x 1))
        simp only [abs_mul,abs_neg,abs_of_pos hα0,abs_of_nonneg hS,abs_of_pos hβ0] at hh
        simp only [abs_mul,abs_of_nonneg (Nat.cast_nonneg n : 0≤(n:ℝ)),abs_of_pos hβ0]
        linarith only [hh]
  have hpre : |E-W| ≤ |b-1| *(5*α*S+(2*α*(C+5)+1)*(n:ℝ))+2*α*|Z| := by
    have hβL := mul_le_mul_of_nonneg_left hL hβ0.le
    have hR : 0≤ |b-1| *(2*S+(C+5)*(n:ℝ)) := by positivity
    have hβL' := mul_le_mul_of_nonneg_right hβhi hR
    have hβZ := mul_le_mul_of_nonneg_right hβhi (abs_nonneg Z)
    nlinarith only [hbound,hβL,hβL',hβZ]
  have hKbound : 5*α*S+(2*α*(C+5)+1)*(n:ℝ)≤K*(|E|+(n:ℝ)) := by
    have hK1 : 5*α/(α-1)+2*α*(C+5)+1≤K := by
      dsimp [K]
      have ha : 0≤(α-1)⁻¹ := by positivity
      have hα1 : 0≤α-1 := by linarith
      rw [div_eq_mul_inv]
      nlinarith [mul_nonneg hα0.le ha,mul_nonneg hα0.le hC]
    have hh := mul_le_mul_of_nonneg_left hSbound (show 0≤5*α by positivity)
    have hhn : (n:ℝ)≤ |E|+(n:ℝ) := by linarith [abs_nonneg E]
    have hhh := mul_le_mul_of_nonneg_left hhn (show 0≤2*α*(C+5)+1 by positivity)
    have hK' := mul_le_mul_of_nonneg_right hK1 (show 0≤ |E|+(n:ℝ) by positivity)
    rw [div_eq_mul_inv] at hh hK'
    nlinarith only [hh,hhh,hK']
  exact hpre.trans (by
    have hh := mul_le_mul_of_nonneg_left hKbound (abs_nonneg (b-1))
    nlinarith only [hh])



/-- The shift correction at width one is controlled by the reciprocal
sum at the true upper endpoint. -/
theorem heldScale_centeredLog_bound {n : ℕ} (x : Fin n→ℝ) {m : ℝ} (hm : 0≤m)
    (hx : ∀ i,x i<1) :
    |logRatioSum (fun i ↦ x i-m) 1-logRatioSum x 1| ≤ m*∑ i,(1-x i)⁻¹ := by
  unfold logRatioSum
  rw [← Finset.sum_sub_distrib,Finset.mul_sum]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  apply Finset.sum_le_sum
  intro i _
  have h : 0<1-x i := sub_pos.mpr (hx i)
  have h' : 0<1-(x i-m) := by linarith
  have hmono : Real.log (1-x i)≤Real.log (1-(x i-m)) :=
    Real.log_le_log h (by linarith)
  rw [div_one,div_one,abs_of_nonneg (sub_nonneg.mpr hmono),← Real.log_div h'.ne' h.ne']
  have hh := Real.log_le_sub_one_of_pos (div_pos h' h)
  apply hh.trans_eq
  field_simp [h.ne']
  ring

/-- Uniform finite-sample score bound after random centering. The
nonregular reciprocal distances remain in the uncentered endpoint
coordinate; all extra terms are of order m times the reciprocal sum. -/
theorem heldScale_centeredScore_bound {n : ℕ} (x : Fin n→ℝ) {α b m C : ℝ}
    (hα : 1<α) (hC : 0≤C) (hm : 0≤m)
    (hb : |b-1|≤1/2) (hbm : |b-m-1|≤1/2) (hβ : 1<α*(b-m))
    (hx : ∀ i,m≤x i ∧ x i<1) (hf : ∀ i,x i<b)
    (hV : (∑ i,(1-x i)⁻¹)≤C*(n:ℝ)) :
    let K := 10*(α+1)*(1+C+(α-1)⁻¹)
    let E := endpointScore α x b
    let W := (α*(b-m)-1)*inverseRatioSum (fun i ↦ x i-m) (b-m)+
      α*(b-m)*logRatioSum (fun i ↦ x i-m) (b-m)
    |E-W| ≤ (K*(1+2*α)+2*α)*(|b-1|+m)*(|E|+(n:ℝ))+
      2*α*(|logRatioSum x 1+(n:ℝ)/α|+m*C*(n:ℝ)) := by
  let K := 10*(α+1)*(1+C+(α-1)⁻¹)
  let E := endpointScore α x b
  let E' := endpointScore α (fun i ↦ x i-m) (b-m)
  let W := (α*(b-m)-1)*inverseRatioSum (fun i ↦ x i-m) (b-m)+
      α*(b-m)*logRatioSum (fun i ↦ x i-m) (b-m)
  have hb0 : 0<b := by linarith [(abs_le.mp hb).1]
  have hK : 0<K := by dsimp [K]; positivity
  have ha : 0<α := by linarith
  have hS : 0 ≤ inverseRatioSum x b := by
    unfold inverseRatioSum
    exact Finset.sum_nonneg fun i _ ↦ div_nonneg (hm.trans (hx i).1) (sub_pos.mpr (hf i)).le
  have hE : E=(α-1)*inverseRatioSum x b-(n:ℝ) := rfl
  have hSbound : inverseRatioSum x b≤(|E|+(n:ℝ))/(α-1) := by
    apply (le_div_iff₀ (sub_pos.mpr hα)).mpr
    linarith [le_abs_self E]
  have hsum : (∑ i,(b-x i)⁻¹)=(inverseRatioSum x b+n)/b := by
    apply (eq_div_iff hb0.ne').mpr
    rw [Finset.sum_mul]
    unfold inverseRatioSum
    have he (i : Fin n) : (b-x i)⁻¹*b=x i/(b-x i)+1 := by
      field_simp [(sub_pos.mpr (hf i)).ne']; ring
    simp_rw [he,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,
      Fintype.card_fin,nsmul_eq_mul,mul_one]
  have hbinv : b⁻¹≤2 := by
    rw [inv_eq_one_div]
    exact (div_le_iff₀ hb0).mpr (by linarith [(abs_le.mp hb).1])
  have hsumB : (α-1)*(∑ i,(b-x i)⁻¹)≤2*α*(|E|+(n:ℝ)) := by
    rw [hsum,div_eq_mul_inv]
    have h := mul_le_mul_of_nonneg_left hbinv
      (show 0≤(α-1)*(inverseRatioSum x b+(n:ℝ)) by exact mul_nonneg (sub_nonneg.mpr hα.le) (add_nonneg hS (Nat.cast_nonneg n)))
    have h' := (le_div_iff₀ (sub_pos.mpr hα)).mp hSbound
    nlinarith [abs_nonneg E,mul_nonneg (sub_nonneg.mpr hα.le) (abs_nonneg E)]
  have hdiff : |E-E'|≤2*α*m*(|E|+(n:ℝ)) := by
    change |(α-1)*inverseRatioSum x b-(n:ℝ)-
      ((α-1)*inverseRatioSum (fun i ↦ x i-m) (b-m)-(n:ℝ))|≤_
    rw [heldScale_shift_inverseRatio,show (α-1)*inverseRatioSum x b-(n:ℝ)-
      ((α-1)*(inverseRatioSum x b-m*∑ i,(b-x i)⁻¹)-(n:ℝ)) =
      m*((α-1)*∑ i,(b-x i)⁻¹) by ring]
    rw [abs_of_nonneg (mul_nonneg hm (mul_nonneg (sub_nonneg.mpr hα.le)
      (Finset.sum_nonneg fun i _ ↦ inv_nonneg.mpr (sub_pos.mpr (hf i)).le)))]
    nlinarith only [mul_le_mul_of_nonneg_left hsumB hm]
  have hS' : |E'|≤|E|+2*α*m*(|E|+(n:ℝ)) := by
    have h := abs_sub E (E-E')
    rw [show E-(E-E')=E' by ring] at h
    linarith only [h,hdiff]
  have hV' : (∑ i,(1-(x i-m))⁻¹)≤C*(n:ℝ) := by
    apply le_trans _ hV
    exact Finset.sum_le_sum fun i _ ↦ (inv_le_inv₀ (by linarith [(hx i).2])
      (sub_pos.mpr (hx i).2)).mpr (by linarith)
  have hZ : |logRatioSum (fun i ↦ x i-m) 1+(n:ℝ)/α|≤
      |logRatioSum x 1+(n:ℝ)/α|+m*C*(n:ℝ) := by
    have h := abs_add_le (logRatioSum (fun i ↦ x i-m) 1-logRatioSum x 1)
      (logRatioSum x 1+(n:ℝ)/α)
    rw [show logRatioSum (fun i ↦ x i-m) 1-logRatioSum x 1+
      (logRatioSum x 1+(n:ℝ)/α)=logRatioSum (fun i ↦ x i-m) 1+(n:ℝ)/α by ring] at h
    have h' := (heldScale_centeredLog_bound x hm (fun i ↦ (hx i).2)).trans
      (mul_le_mul_of_nonneg_left hV hm)
    linarith only [h,h']
  have hh := heldScale_score_discrepancy (fun i ↦ x i-m) hα hC hbm hβ
    (fun i ↦ ⟨sub_nonneg.mpr (hx i).1,by linarith [(hx i).2]⟩)
    (fun i ↦ by linarith [hf i]) hV'
  change |E'-W| ≤K*|b-m-1| *(|E'|+(n:ℝ))+2*α*|logRatioSum (fun i ↦ x i-m) 1+(n:ℝ)/α| at hh
  -- Since the shift is to the right, E'≤E, but can be more negative.
  -- The additional product below is deliberately retained in the bound.
  have hnear : |b-m-1|≤|b-1|+m := by
    have h := abs_sub (b-1) m
    rw [abs_of_nonneg hm,show b-1-m=b-m-1 by ring] at h
    exact h
  have hm1 : m≤1 := by linarith [(abs_le.mp hb).2,(abs_le.mp hbm).1]
  have hS'' : |E'|+(n:ℝ)≤(1+2*α*m)*(|E|+(n:ℝ)) := by nlinarith only [hS']
  have hh1 := mul_le_mul_of_nonneg_left hS'' (show 0≤K*|b-m-1| by positivity)
  have hh2 := mul_le_mul_of_nonneg_left hZ (show 0≤2*α by positivity)
  have htri := abs_sub_le E E' W
  have hmult : K*|b-m-1| *((1+2*α*m)*(|E|+(n:ℝ)))≤
      K*(1+2*α)*(|b-1|+m)*(|E|+(n:ℝ)) := by
    have h1 := mul_le_mul_of_nonneg_left hnear hK.le
    have h2 : 1+2*α*m≤1+2*α := by nlinarith only [mul_le_mul_of_nonneg_left hm1 (show 0≤2*α by positivity)]
    have h3 := mul_le_mul h1 h2 (show 0≤1+2*α*m by positivity)
      (show 0≤K*(|b-1|+m) by positivity)
    have h4 := mul_le_mul_of_nonneg_right h3 (show 0≤|E|+(n:ℝ) by positivity)
    nlinarith only [h4]
  have hmE := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_left (show m≤|b-1|+m by linarith [abs_nonneg (b-1)])
      (show 0≤2*α by positivity)) (show 0≤|E|+(n:ℝ) by positivity)
  change |E-W| ≤ (K*(1+2*α)+2*α)*(|b-1|+m)*(|E|+(n:ℝ))+
      2*α*(|logRatioSum x 1+(n:ℝ)/α|+m*C*(n:ℝ))
  nlinarith only [htri,hdiff,hh,hh1,hh2,hmult,hmE]


/-- Shape trial feasibility expressed in the absolute upper-endpoint
coordinate after subtracting the sample minimum. -/
theorem heldScale_negative_trial_mem {n : ℕ} (x : Fin n→ℝ) {α b m : ℝ}
    (hα : 0<α) (hb : 0<b-m) (hβ : 1<α*(b-m))
    (hx : ∀ i,m≤x i) (hf : ∀ i,x i<b) :
    -1/(α*(b-m))∈UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α) := by
  have hden : 0<α*(b-m) := mul_pos hα hb
  have hξ : -1< -1/(α*(b-m)) := (lt_div_iff₀ hden).mpr (by linarith)
  refine ⟨hξ.le,one_div_pos.mpr hα,fun i ↦ ⟨sub_nonneg.mpr (hx i),?_⟩⟩
  rw [ite_eq_right hξ.ne']
  have he : 1/α+(-1/(α*(b-m)))*(x i-m)=(b-x i)/(α*(b-m)) := by
    field_simp [hα.ne',hb.ne']
    ring
  rw [he]
  exact div_pos (sub_pos.mpr (hf i)) hden

/-- Strict score signs at two absolute endpoint trials bracket the
actual shape maximizer. The left trial need not be feasible; the
support condition already excludes it. -/
theorem heldScale_centered_width_bracket {n : ℕ} (x : Fin n→ℝ) {α m L U ξ : ℝ}
    (hα : 0<α) (hL : 0<L-m) (hU : 0<U-m)
    (hβL : 1<α*(L-m)) (hβU : 1<α*(U-m))
    (hx : ∀ i,m≤x i) {j : Fin n} (hj : 1/α<x j-m)
    (hξ : ξ∈UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α))
    (hm : IsMaxOn (UnivariateML.GPD.logLik (fun i ↦ x i-m) (1/α))
      (UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α)) ξ)
    (hfU : ∀ i,x i<U)
    (hscoreU : (α*(U-m)-1)*inverseRatioSum (fun i ↦ x i-m) (U-m)+
      α*(U-m)*logRatioSum (fun i ↦ x i-m) (U-m)<0)
    (hscoreL : (∀ i,x i<L) → 0<
      (α*(L-m)-1)*inverseRatioSum (fun i ↦ x i-m) (L-m)+
        α*(L-m)*logRatioSum (fun i ↦ x i-m) (L-m)) :
    ξ<0 ∧ L< -(1/α)/ξ+m ∧ -(1/α)/ξ+m<U := by
  let y : Fin n→ℝ := fun i ↦ x i-m
  have htU := heldScale_negative_trial_mem x hα hU hβU hx hfU
  have hdU := heldScale_shape_deriv_negative y hα hU (fun i ↦ by dsimp [y]; linarith [hfU i])
  have hUξ := (heldScale_shape_derivative_bracket y (one_div_pos.mpr hα) hj htU hξ hm hdU).2
    (mul_neg_of_pos_of_neg (mul_pos hα hU) hscoreU)
  have hξ0 : ξ<0 := hUξ.trans (div_neg_of_neg_of_pos (by norm_num) (mul_pos hα hU))
  refine ⟨hξ0,?_,?_⟩
  · by_cases hfL : ∀ i,x i<L
    · have htL := heldScale_negative_trial_mem x hα hL hβL hx hfL
      have hdL := heldScale_shape_deriv_negative y hα hL (fun i ↦ by dsimp [y]; linarith [hfL i])
      have hLξ := (heldScale_shape_derivative_bracket y (one_div_pos.mpr hα) hj htL hξ hm hdL).1
        (mul_pos (mul_pos hα hL) (hscoreL hfL))
      have hh := (div_lt_iff₀ (mul_pos hα hL)).mp hLξ
      have hh' : (L-m)*(-ξ)<1/α := (lt_div_iff₀ hα).mpr (by nlinarith only [hh])
      apply (lt_of_lt_of_le (b:=-(1/α)/ξ+m))
      · rw [show -(1/α)/ξ= (1/α)/(-ξ) by ring]
        exact (sub_lt_iff_lt_add.mp ((lt_div_iff₀ (neg_pos.mpr hξ0)).mpr hh'))
      · exact le_rfl
    · push Not at hfL
      obtain ⟨i,hi⟩ := hfL
      have hne : ξ≠-1 := by
        intro e
        have H := (hξ.2.2 j).2
        rw [e] at H
        simp at H
        rw [one_div] at hj; linarith
      have hpos : 0<1/α+ξ*(x i-m) := by
        simpa only [ite_eq_right hne] using (hξ.2.2 i).2
      have hh : (x i-m)*(-ξ)<1/α := by nlinarith only [hpos]
      have h := (lt_div_iff₀ (neg_pos.mpr hξ0)).mpr hh
      rw [show -(1/α)/ξ=(1/α)/(-ξ) by ring]
      linarith
  · have hh := (lt_div_iff₀ (mul_pos hα hU)).mp hUξ
    have hh' : 1/α<(U-m)*(-ξ) := (div_lt_iff₀ hα).mpr (by nlinarith only [hh])
    rw [show -(1/α)/ξ=(1/α)/(-ξ) by ring]
    exact (lt_sub_iff_add_lt).mp ((div_lt_iff₀ (neg_pos.mpr hξ0)).mpr hh')


/-- A deterministic sandwich using the same endpoint oracle for both
the uncentered and randomly centered shape-only fits. -/
theorem heldScale_centered_sandwich {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {α b m C r δ R κ ξ : ℝ}
    (hα : 1<α) (hC : 0≤C) (hr : 0<r) (hδ : 0<δ) (hκ : 0<κ)
    (hm : 0≤m) (hx : ∀ i,0<x i ∧ m≤x i ∧ x i<1)
    (hbf : ∀ i,x i<b) (hB : endpointScore α x b=0)
    (hR : |b-1|≤R/r) (hnear : (R+δ)/r+m≤1/2)
    (hshape : 1<α*(1-(R+δ)/r-m))
    (hV : (∑ i,(1-x i)⁻¹)≤C*(n:ℝ))
    {j : Fin n} (hj : 1/α<x j-m)
    (hξ : ξ∈UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α))
    (hfit : IsMaxOn (UnivariateML.GPD.logLik (fun i ↦ x i-m) (1/α))
      (UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) (1/α)) ξ)
    (hcurv : ∀ t, |t-b|=δ/r → (∀ i,x i<t) →
      κ*r≤|endpointScore α x t|)
    (hsmall : let K := 10*(α+1)*(1+C+(α-1)⁻¹)*(1+2*α)+2*α
      K*((R+δ)/r+m)≤1/4 ∧
      K*((R+δ)/r+m)*(n:ℝ)+2*α*(|logRatioSum x 1+(n:ℝ)/α|+m*C*(n:ℝ))≤κ*r/4) :
    ξ<0 ∧ |-(1/α)/ξ+m-b|<δ/r := by
  let L := b-δ/r
  let U := b+δ/r
  let K := 10*(α+1)*(1+C+(α-1)⁻¹)*(1+2*α)+2*α
  have hK : 0<K := by dsimp [K]; positivity
  have ha : 0<α := by linarith
  have hstep : 0<δ/r := div_pos hδ hr
  have hnear' (t : ℝ) (ht : |t-b|=δ/r) : |t-1|≤(R+δ)/r := by
    have h := abs_sub_le t b 1
    rw [ht] at h
    rw [add_div]
    linarith only [h,hR]
  have hfitnear (t : ℝ) (ht : |t-b|=δ/r) :
      |t-1|≤1/2 ∧ |t-m-1|≤1/2 ∧ 0<t-m ∧ 1<α*(t-m) := by
    have hh := hnear' t ht
    have h := abs_sub (t-1) m
    rw [abs_of_nonneg hm,show t-1-m=t-m-1 by ring] at h
    have h1 : |t-m-1|≤1/2 := by linarith only [h,hnear,hh]
    have h2 : 1-(R+δ)/r-m≤t-m := by linarith only [(abs_le.mp hh).1]
    exact ⟨by linarith only [hh,hnear,hm],h1,by linarith [(abs_le.mp h1).1],
      hshape.trans_le (mul_le_mul_of_nonneg_left h2 ha.le)⟩
  have hLstep : |L-b|=δ/r := by dsimp [L]; rw [show b-δ/r-b= -(δ/r) by ring,abs_neg,abs_of_pos hstep]
  have hUstep : |U-b|=δ/r := by dsimp [U]; rw [show b+δ/r-b=δ/r by ring,abs_of_pos hstep]
  have hbound (t : ℝ) (ht : |t-b|=δ/r) (hf : ∀ i,x i<t) :
      |endpointScore α x t-((α*(t-m)-1)*inverseRatioSum (fun i ↦ x i-m) (t-m)+
      α*(t-m)*logRatioSum (fun i ↦ x i-m) (t-m))|≤|endpointScore α x t|/2 := by
    obtain ⟨ht1,ht2,ht3,ht4⟩ := hfitnear t ht
    have h := heldScale_centeredScore_bound x hα hC hm ht1 ht2 ht4
      (fun i ↦ (hx i).2) hf hV
    let E := endpointScore α x t
    let W := (α*(t-m)-1)*inverseRatioSum (fun i ↦ x i-m) (t-m)+
      α*(t-m)*logRatioSum (fun i ↦ x i-m) (t-m)
    change |E-W|≤K*(|t-1|+m)*(|E|+(n:ℝ))+
      2*α*(|logRatioSum x 1+(n:ℝ)/α|+m*C*(n:ℝ)) at h
    change K*((R+δ)/r+m)≤1/4 ∧
      K*((R+δ)/r+m)*(n:ℝ)+2*α*(|logRatioSum x 1+(n:ℝ)/α|+m*C*(n:ℝ))≤κ*r/4 at hsmall
    have hcoef := mul_le_mul_of_nonneg_left (add_le_add_right (hnear' t ht) m) hK.le
    have hh := mul_le_mul_of_nonneg_right hcoef (show 0≤|E|+(n:ℝ) by positivity)
    have hmul := mul_le_mul_of_nonneg_right hsmall.1 (abs_nonneg E)
    have hc := hcurv t ht hf
    change κ*r≤|E| at hc
    nlinarith only [h,hh,hmul,hsmall.2,hc]
  have hanti := endpointScore_strictAnti hn hα x (fun i ↦ (hx i).1)
  have hfU : ∀ i,x i<U := fun i ↦ (hbf i).trans (by dsimp [U]; linarith)
  have hEU : endpointScore α x U<0 := by
    simpa only [hB] using hanti hbf hfU (show b<U by dsimp [U]; linarith)
  have hWU : (α*(U-m)-1)*inverseRatioSum (fun i ↦ x i-m) (U-m)+
      α*(U-m)*logRatioSum (fun i ↦ x i-m) (U-m)<0 := by
    have h := hbound U hUstep hfU
    rw [abs_of_neg hEU] at h
    linarith only [(abs_le.mp h).1,hEU]
  have hWL (hfL : ∀ i,x i<L) : 0<
      (α*(L-m)-1)*inverseRatioSum (fun i ↦ x i-m) (L-m)+
      α*(L-m)*logRatioSum (fun i ↦ x i-m) (L-m) := by
    have hEL : 0<endpointScore α x L := by
      simpa only [hB] using hanti hfL hbf (show L<b by dsimp [L]; linarith)
    have h := hbound L hLstep hfL
    rw [abs_of_pos hEL] at h
    linarith only [(abs_le.mp h).2,hEL]
  have H := heldScale_centered_width_bracket x ha (hfitnear L hLstep).2.2.1
    (hfitnear U hUstep).2.2.1 (hfitnear L hLstep).2.2.2 (hfitnear U hUstep).2.2.2
    (fun i ↦ (hx i).2.1) hj hξ hfit hfU hWU hWL
  refine ⟨H.1,abs_lt.mpr ⟨?_,?_⟩⟩ <;> dsimp [L,U] at H <;> linarith only [H.2.1,H.2.2]


theorem heldScale_negative_span_ae {α : ℝ} (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, 1/α<sampleMax s n ω-sampleMin s n ω := by
  let := powerBetaLaw_probability (show 0<α by linarith)
  have hscale : 0<1/α := one_div_pos.mpr (by linarith)
  have hscale' : 1/α<1 := (div_lt_iff₀ (show 0<α by linarith)).mpr (by simpa)
  let A := (1-1/α)/4
  let B := 1-A
  have hA : 0<A := by dsimp [A]; linarith
  have hA1 : A<1 := by dsimp [A]; linarith
  have hB : 0<B := by dsimp [B]; linarith
  have hB1 : B<1 := by dsimp [B]; linarith
  have hAμ : 0<(powerBetaLaw α).real (Iic A) := by
    rw [← cdf_eq_real,lower_tail_cdf hα hA hA1,sub_pos]
    simpa using Real.rpow_lt_rpow (show 0≤1-A by linarith) (show 1-A<1 by linarith) (show 0<α by linarith)
  have hBμ : 0<(powerBetaLaw α).real (Ioi B) := by
    rw [← compl_Iic,probReal_compl_eq_one_sub measurableSet_Iic,← cdf_eq_real,
      lower_tail_cdf hα hB hB1,sub_sub_cancel]
    exact Real.rpow_pos_of_pos (by linarith) _
  exact heldScale_span_eventually s hAμ (hBμ.trans_le (measureReal_mono Ioi_subset_Ici_self))
    (by dsimp [A,B]; linarith)


/-- Rate transfer from the complete endpoint oracle to the actual
held-scale, freely centered fit. The curvature event is proved below
for the critical and fractional regimes. -/
theorem heldScale_centered_oracle_transfer {α : ℝ} (hα : 1<α)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hf : HeldScaleThresholdFits s (1/α) M X)
    (r : ℕ→ℝ) (hrInf : Tendsto r atTop atTop)
    (hratio : Tendsto (fun (n : ℕ) ↦ Real.sqrt (n:ℝ)/r n) atTop (𝓝 0))
    (hrsub : Tendsto (fun n ↦ r n/(n:ℝ)) atTop (𝓝 0))
    (hbt : BoundedInProbability P (fun n ω ↦ r n*((endpointOracle s).estimate n ω-1)))
    (T : ℕ→Ω→ℝ) (hT : BoundedInProbability P T)
    (hcurve : ∀ R>0,∀ δ>0,∃ κ>0,∃ G : ℕ→Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ᶠ n in atTop,∀ᵐ ω ∂P,ω∈G n →
        |r n*((endpointOracle s).estimate n ω-1)|≤R → |T n ω|≤R →
        ∀ t, |t-(endpointOracle s).estimate n ω|=δ/r n →
          (∀ i : Fin n,s.obs i ω<t) → κ*r n≤|endpointScore α
            (fun i : Fin n ↦ s.obs i ω) t|) :
    TendstoInMeasure P (fun n ω ↦ r n*(-(1/α)/X.estimate n ω-
      (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0) := by
  let := powerBetaLaw_probability (show 0<α by linarith)
  let := isProbabilityMeasure_expMeasure (show 0<α by linarith)
  let C := α/(α-1)+1
  have hC : 0<C := by dsimp [C]; positivity
  let K := 10*(α+1)*(1+C+(α-1)⁻¹)*(1+2*α)+2*α
  have hK : 0<K := by dsimp [K]; positivity
  let b := (endpointOracle s).estimate
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let Z n ω := (logRatioSum (fun i : Fin n ↦ s.obs i ω) 1+(n:ℝ)/α)/N n
  let J (n : ℕ) ω := (n:ℝ)*sampleMin s n ω
  have hZ : BoundedInProbability P Z := centeredLog_tight hα s
  have hJ : BoundedInProbability P J := boundedInProbability_of_limit (sample_min_limit hα s)
  let Bad n := {ω | ¬ (1/α<sampleMax s n ω-sampleMin s n ω ∧
    (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ))}
  have hBad : Tendsto (fun n ↦ P (Bad n)) atTop (𝓝 0) := by
    have hV : ∀ᵐ ω ∂P,∀ᶠ n in atTop,
        (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ) := by
      filter_upwards [truth_inverse_lln hα s] with ω hw
      filter_upwards [hw.eventually (Iio_mem_nhds (show α/(α-1)<C by dsimp [C]; linarith)),
        eventually_gt_atTop (0:ℕ)] with n hn hn0
      have hN : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
      unfold empiricalMean at hn
      rw [smul_eq_mul,← div_eq_inv_mul,← Fin.sum_univ_eq_sum_range] at hn
      exact ((div_lt_iff₀ hN).mp hn).le
    rw [show (fun n ↦ P (Bad n))=(fun n ↦ P (Bad n)ᶜᶜ) by simp]
    apply failure_tendsto_of_ae_eventually (G:=fun n ↦ (Bad n)ᶜ)
    · intro n
      have hmin := aemeasurable_sampleMin s n
      have hmax : AEMeasurable (sampleMax s n) P :=
        (aemeasurable_sampleMin (reflectedSample s) n).neg
      have hVmeas : AEMeasurable (fun ω ↦ ∑ i : Fin n,(1-s.obs i ω)⁻¹) P :=
        Finset.aemeasurable_fun_sum _ fun i _ ↦ ((s.law i).aemeasurable.const_sub 1).inv
      have h1 := nullMeasurableSet_lt (μ:=P) (f:=fun _ : Ω ↦ 1/α) aemeasurable_const (hmax.sub hmin)
      have h2 := nullMeasurableSet_le hVmeas (aemeasurable_const (b:=C*(n:ℝ)))
      rw [show (Bad n)ᶜ={ω | 1/α<sampleMax s n ω-sampleMin s n ω} ∩
        {ω | (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ)} by
          ext ω; simp only [Bad,mem_compl_iff,mem_setOf_eq,not_not,mem_inter_iff]]
      exact h1.inter h2
    · filter_upwards [heldScale_negative_span_ae hα s,hV] with ω hw hv
      filter_upwards [hw,hv] with n hn hn'
      change ¬¬(1/α<sampleMax s n ω-sampleMin s n ω ∧
        (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ))
      exact not_not.mpr ⟨hn,hn'⟩
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.half_pos hη.ne'
  have hη4 : 0<η/2/2 := ENNReal.half_pos hη2.ne'
  have hη8 : 0<η/2/2/2 := ENNReal.half_pos hη4.ne'
  obtain ⟨Rb,hRb,hbt⟩ := hbt (η/2/2/2) hη8
  obtain ⟨Rz,hRz,hZt⟩ := hZ (η/2/2/2) hη8
  obtain ⟨Rm,hRm,hJt⟩ := hJ (η/2/2/2) hη8
  obtain ⟨Rt,hRt,hTt⟩ := hT (η/2/2/2) hη8
  let R := Rb+Rz+Rm+Rt+1
  have hR : 0<R := by dsimp [R]; linarith
  let δ := ε/2
  have hδ : 0<δ := by dsimp [δ]; positivity
  obtain ⟨κ,hκ,G,hG,hcurv⟩ := hcurve R hR δ hδ
  have hbad := union_zero hBad hG
  have hnInf := tendsto_natCast_atTop_atTop (R:=ℝ)
  have hnear0 : Tendsto (fun n ↦ (R+δ)/r n+R/(n:ℝ)) atTop (𝓝 0) := by
    simpa using ((tendsto_const_nhds (x:=R+δ)).div_atTop hrInf).add
      ((tendsto_const_nhds (x:=R)).div_atTop hnInf)
  have hsmall0 : Tendsto (fun n ↦ K*((R+δ)/r n+R/(n:ℝ))) atTop (𝓝 0) := by
    simpa using hnear0.const_mul K
  have hratio2 : Tendsto (fun (n : ℕ) ↦ (n:ℝ)/(r n)^2) atTop (𝓝 0) := by
    have hh := hratio.pow 2
    simp only [zero_pow (by norm_num : (2:ℕ)≠0)] at hh
    apply hh.congr
    intro n
    rw [div_pow,Real.sq_sqrt (Nat.cast_nonneg n)]
  have hsmall1 : Tendsto (fun (n : ℕ) ↦ K*(R+δ)*((n:ℝ)/(r n)^2)+K*R/r n+
      2*α*(R*(N n/r n)+R*C/r n)) atTop (𝓝 0) := by
    have h1 := hratio2.const_mul (K*(R+δ))
    have h2 := (tendsto_const_nhds (x:=K*R)).div_atTop hrInf
    have h3 := hratio.const_mul R
    have h4 := (tendsto_const_nhds (x:=R*C)).div_atTop hrInf
    simpa [N] using (h1.add h2).add ((h3.add h4).const_mul (2*α))
  have hshape0 : Tendsto (fun n ↦ α*(1-((R+δ)/r n+R/(n:ℝ)))) atTop (𝓝 α) := by
    simpa using ((tendsto_const_nhds (x:=(1:ℝ))).sub hnear0).const_mul α
  have hmin0 : Tendsto (fun n ↦ R*(r n/(n:ℝ))) atTop (𝓝 0) := by simpa using hrsub.const_mul R
  filter_upwards [hbt,hZt,hJt,hTt,hbad.eventually (Iio_mem_nhds hη4),hcurv,
    eventually_gt_atTop (0:ℕ),hrInf.eventually (eventually_gt_atTop 0),
    hnear0.eventually (Iio_mem_nhds (show (0:ℝ)<1/2 by norm_num)),
    hsmall0.eventually (Iio_mem_nhds (show (0:ℝ)<1/4 by norm_num)),
    hsmall1.eventually (Iio_mem_nhds (show 0<κ/4 by positivity)),
    hshape0.eventually (Ioi_mem_nhds hα),hmin0.eventually (Iio_mem_nhds hδ)]
    with n hbTail hzTail hjTail htTail hBadn hcurv hn hr hnear hsmall hsmall' hshape hm0
  let B := {ω | Rb<‖r n*(b n ω-1)‖}
  let F := {ω | Rz<‖Z n ω‖}
  let H := {ω | Rm<‖J n ω‖}
  let D := {ω | Rt<‖T n ω‖}
  refine (measure_mono_ae (t:=((B∪F)∪(H∪D))∪(Bad n∪(G n)ᶜ)) ?_).trans ?_
  · have hsup : ∀ᵐ ω ∂P,∀ i : Fin n,0<s.obs i ω ∧ s.obs i ω<1 :=
      ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<1) (by fun_prop)).mpr
        (powerBetaLaw_support (by linarith))
    filter_upwards [hcurv,hsup,hf n hn,endpointOracle_root hα s hn] with ω hcurve hx hfit horr
    intro hfail
    by_contra hnot
    have hB' : ‖r n*(b n ω-1)‖≤Rb := le_of_not_gt fun h ↦ hnot (Or.inl (Or.inl (Or.inl h)))
    have hZ' : ‖Z n ω‖≤Rz := le_of_not_gt fun h ↦ hnot (Or.inl (Or.inl (Or.inr h)))
    have hJ' : ‖J n ω‖≤Rm := le_of_not_gt fun h ↦ hnot (Or.inl (Or.inr (Or.inl h)))
    have hT' : ‖T n ω‖≤Rt := le_of_not_gt fun h ↦ hnot (Or.inl (Or.inr (Or.inr h)))
    have hG' : ω∈G n := by by_contra h; exact hnot (Or.inr (Or.inr h))
    have hg : 1/α<sampleMax s n ω-sampleMin s n ω ∧
      (∑ i : Fin n,(1-s.obs i ω)⁻¹)≤C*(n:ℝ) :=
      not_not.mp (fun h ↦ hnot (Or.inr (Or.inl h)))
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    let m := sampleMin s n ω
    have hR' : |b n ω-1|≤R/r n := by
      apply (le_div_iff₀ hr).mpr
      rw [Real.norm_eq_abs,abs_mul,abs_of_pos hr] at hB'
      have hh := hB'.trans (show Rb≤R by dsimp [R]; linarith)
      simpa only [mul_comm] using hh
    have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hN : 0<N n := Real.sqrt_pos.mpr hnR
    have hmmin : ∀ i,m≤x i := by
      rw [show m=UnivariateML.Endpoint.sampleMin hn x from sampleMin_eq_fin s hn ω]
      exact (UnivariateML.Endpoint.min_spec hn x).1
    have hm0' : 0≤m := by
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
      rw [show m=UnivariateML.Endpoint.sampleMin hn x from sampleMin_eq_fin s hn ω,← hi]
      exact (hx i).1.le
    have hmR : m≤R/(n:ℝ) := by
      apply (le_div_iff₀ hnR).mpr
      change ‖(n:ℝ)*m‖≤Rm at hJ'
      rw [Real.norm_of_nonneg (mul_nonneg hnR.le hm0')] at hJ'
      have hh : m*(n:ℝ)≤Rm := by simpa only [mul_comm] using hJ'
      exact hh.trans (by dsimp [R]; linarith)
    have hZR : |logRatioSum x 1+(n:ℝ)/α|≤R*N n := by
      change ‖(logRatioSum x 1+(n:ℝ)/α)/N n‖≤Rz at hZ'
      rw [Real.norm_eq_abs,abs_div,abs_of_pos hN] at hZ'
      exact ((div_le_iff₀ hN).mp hZ').trans
        (mul_le_mul_of_nonneg_right (show Rz≤R by dsimp [R]; linarith) hN.le)
    obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn x).2
    have hj' : 1/α<x j-m := by
      rw [hj,← sampleMax_eq_fin s hn ω]
      exact hg.1
    have hprof := heldScale_min_profile hn (one_div_pos.mpr (by linarith : 0<α))
      s ω hg.1 hfit.1 hfit.2
    have hnear' : (R+δ)/r n+m≤1/2 := by linarith only [hnear,hmR]
    have hshape' : 1<α*(1-(R+δ)/r n-m) := by
      have ha : 0<α := by linarith
      nlinarith only [hshape,mul_le_mul_of_nonneg_left hmR ha.le]
    have hsmall0 : K*((R+δ)/r n+m)≤1/4 := by
      exact (mul_le_mul_of_nonneg_left (add_le_add_right hmR ((R+δ)/r n)) hK.le).trans
        (by linarith only [hsmall,add_comm ((R+δ)/r n) (R/(n:ℝ))])
    have hsmall1 : K*((R+δ)/r n+m)*(n:ℝ)+
        2*α*(|logRatioSum x 1+(n:ℝ)/α|+m*C*(n:ℝ))≤κ*r n/4 := by
      have hM := mul_le_mul_of_nonneg_right hmR hnR.le
      have hM' : m*(n:ℝ)≤R := by field_simp at hM; exact hM
      have h1 := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
        (add_le_add_right hmR ((R+δ)/r n)) hK.le) hnR.le
      have h2 := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hmR hC.le) hnR.le
      have h3 := mul_le_mul_of_nonneg_left (add_le_add hZR h2) (show 0≤2*α by positivity)
      have h4 := add_le_add h1 h3
      have he : (K*(((R+δ)/r n)+(R/(n:ℝ)))*(n:ℝ)+
          2*α*(R*N n+R/(n:ℝ)*C*(n:ℝ)))/r n =
          K*(R+δ)*((n:ℝ)/(r n)^2)+K*R/r n+2*α*(R*(N n/r n)+R*C/r n) := by
        field_simp [hr.ne',hnR.ne']
      -- Use the normalized smallness bound, then multiply back.
      have h5 := (div_lt_iff₀ hr).mp (show _/r n<κ/4 by rw [he]; exact hsmall')
      nlinarith only [h4,h5]
    have hBO : |r n*(b n ω-1)|≤R := by
      simpa only [Real.norm_eq_abs] using (hB'.trans (show Rb≤R by dsimp [R]; linarith))
    have hTO : |T n ω|≤R := by
      simpa only [Real.norm_eq_abs] using (hT'.trans (show Rt≤R by dsimp [R]; linarith))
    have hcurv' := hcurve hG' hBO hTO
    have hsand := heldScale_centered_sandwich hn x hα hC.le hr hδ hκ hm0'
      (fun i ↦ ⟨(hx i).1,hmmin i,(hx i).2⟩) horr.1 horr.2 hR' hnear' hshape' hg.2 hj'
      hprof.2.2.1 hprof.2.2.2 hcurv' ⟨hsmall0,hsmall1⟩
    have hminR : r n*m<δ := by
      have hh := mul_le_mul_of_nonneg_left hmR hr.le
      calc
        _ ≤ r n*(R/(n:ℝ)) := hh
        _ < δ := by rw [show r n*(R/(n:ℝ))=R*(r n/(n:ℝ)) by ring]; exact hm0
    have hwidth : r n*|-(1/α)/X.estimate n ω+m-b n ω|<δ := by
      have h := mul_lt_mul_of_pos_left hsand.2 hr
      rwa [show r n*(δ/r n)=δ by field_simp] at h
    change ε≤‖r n*(-(1/α)/X.estimate n ω-b n ω)-0‖ at hfail
    rw [sub_zero,Real.norm_eq_abs,abs_mul,abs_of_pos hr] at hfail
    have htri := abs_sub (-(1/α)/X.estimate n ω+m-b n ω) m
    rw [show -(1/α)/X.estimate n ω+m-b n ω-m= -(1/α)/X.estimate n ω-b n ω by ring,
      abs_of_nonneg hm0'] at htri
    have h := mul_le_mul_of_nonneg_left htri hr.le
    dsimp [δ] at hminR hwidth
    nlinarith only [h,hfail,hwidth,hminR]
  · have hBF := (measure_union_le B F).trans_lt (ENNReal.add_lt_add hbTail hzTail)
    have hHD := (measure_union_le H D).trans_lt (ENNReal.add_lt_add hjTail htTail)
    have hBF' : P (B∪F)<η/2/2 := by simpa only [ENNReal.add_halves] using hBF
    have hHD' : P (H∪D)<η/2/2 := by simpa only [ENNReal.add_halves] using hHD
    have hAll := (measure_union_le (B∪F) (H∪D)).trans_lt
      (ENNReal.add_lt_add hBF' hHD')
    have hAll' : P ((B∪F)∪(H∪D))<η/2 := by simpa only [ENNReal.add_halves] using hAll
    apply le_of_lt
    apply (measure_union_le _ _).trans_lt
    have hbad' : P (Bad n∪(G n)ᶜ)<η/2 := hBadn.trans_le ENNReal.half_le_self
    simpa only [ENNReal.add_halves] using ENNReal.add_lt_add hAll' hbad'

/-- Fractional oracle score separation from one extreme observation. -/
theorem heldScale_fractional_centered_error {α : ℝ} (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    TendstoInMeasure P (fun n ω ↦ endpointScale α n*(-(1/α)/X.estimate n ω-
      (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0) := by
  let := poissonLaw_probability α
  let := Threshold.weibullExtremeLaw_probability (α:=α) (c:=1) (by norm_num)
  let r := endpointScale α
  let T n ω := r n*Threshold.sampleMin (distanceSample s) n ω
  have hrInf := endpointScale_tendsto_atTop (show 0<α by linarith)
  apply heldScale_centered_oracle_transfer hα s M X hm r hrInf
    (sqrt_div_endpointScale_limit hα h2) (fractional_rate_sublinear hα)
    (boundedInProbability_of_limit (endpointOracle_limit hα h2 s)) T
    (boundedInProbability_of_limit (distance_min_limit hα s))
  intro R hR δ hδ
  let κ := (α-1)*δ/(2*(2*R+δ)^2)
  have hκ : 0<κ := by dsimp [κ]; positivity
  refine ⟨κ,hκ,fun _ ↦ univ,by simp,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hrInf.eventually (eventually_gt_atTop (2*R))]
    with n hn hrR
  have hr : 0<r n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hsup : ∀ᵐ ω ∂P,∀ i : Fin n,0<s.obs i ω ∧ s.obs i ω<1 :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<1) (by fun_prop)).mpr
      (powerBetaLaw_support (by linarith))
  filter_upwards [hsup,endpointOracle_root hα s hn] with ω hx hb
  intro _ hB hT t ht hf
  let b := (endpointOracle s).estimate n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hB' : r n*|b-1|≤R := by
    simpa [r,abs_mul,abs_of_pos hr] using hB
  obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.min_spec hn
    (fun i : Fin n ↦ (distanceSample s).obs i ω)).2
  have hj' : Threshold.sampleMin (distanceSample s) n ω=1-x j := by
    rw [Threshold.sampleMin_eq_fin _ hn]
    exact hj.symm
  have hT' : r n*(1-x j)≤R := by
    change |r n*Threshold.sampleMin (distanceSample s) n ω|≤R at hT
    rw [hj',abs_of_nonneg (mul_nonneg hr.le (sub_nonneg.mpr (hx j).2.le))] at hT
    exact hT
  have hjhalf : 1/2≤x j := by
    by_contra! H
    nlinarith only [hrR,hT',mul_lt_mul_of_pos_left H hr]
  have hgapB : r n*(b-x j)≤2*R := by
    have h := mul_le_mul_of_nonneg_left (le_abs_self (b-1)) hr.le
    nlinarith only [h,hT',hB']
  have hgapT : r n*(t-x j)≤2*R+δ := by
    have hh := mul_le_mul_of_nonneg_left (le_abs_self (t-b)) hr.le
    rw [ht,show r n*(δ/r n)=δ by field_simp] at hh
    nlinarith only [hh,hgapB]
  have hBpos : 0<b-x j := sub_pos.mpr (hb.1 j)
  have hTpos : 0<t-x j := sub_pos.mpr (hf j)
  have hQ : (r n)^2/(2*(2*R+δ)^2)≤
      ∑ i,x i/((t-x i)*(b-x i)) := by
    have hB' : b-x j≤(2*R+δ)/r n := (le_div_iff₀ hr).mpr (by
      have hh : r n*(b-x j)≤2*R+δ := hgapB.trans (by linarith)
      simpa only [mul_comm] using hh)
    have hT' : t-x j≤(2*R+δ)/r n := (le_div_iff₀ hr).mpr (by simpa only [mul_comm] using hgapT)
    have hmul := mul_le_mul hT' hB' hBpos.le (by positivity : 0≤(2*R+δ)/r n)
    have hfrac : (r n)^2/(2*(2*R+δ)^2)≤x j/((t-x j)*(b-x j)) := by
      calc
        _ = (1/2:ℝ)/(((2*R+δ)/r n)^2) := by field_simp
        _ ≤ (1/2:ℝ)/((t-x j)*(b-x j)) :=
          div_le_div_of_nonneg_left (by norm_num) (mul_pos hTpos hBpos) (by simpa [pow_two] using hmul)
        _ ≤ _ := div_le_div_of_nonneg_right hjhalf (mul_pos hTpos hBpos).le
    exact hfrac.trans (Finset.single_le_sum (fun i _ ↦ div_nonneg (hx i).1.le
      (mul_nonneg (sub_nonneg.mpr (hf i).le) (sub_nonneg.mpr (hb.1 i).le))) (Finset.mem_univ j))
  rw [heldScale_score_secant x hα (fun i ↦ (hx i).1) hf hb.1 hb.2,ht]
  have h := mul_le_mul_of_nonneg_left hQ (show 0≤(α-1)*(δ/r n) by positivity)
  convert h using 1
  dsimp [κ]
  field_simp [hr.ne']

/-- Critical oracle separation from the logarithmically divergent
truncated curvature, at both test points. -/
theorem heldScale_critical_centered_error
    (s : IIDSample P (powerBetaLaw 2)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/2) M X) :
    TendstoInMeasure P (fun n ω ↦ criticalRate n*(-(1/2)/X.estimate n ω-
      (endpointOracle s).estimate n ω)) atTop (fun _ ↦ 0) := by
  let r := criticalRate
  have hT : BoundedInProbability P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) := by
    intro η hη
    exact ⟨0,le_rfl,Eventually.of_forall fun _ ↦ by simpa using hη⟩
  apply heldScale_centered_oracle_transfer (by norm_num : (1:ℝ)<2) s M X hm r
    criticalRate_atTop critical_sqrt_ratio critical_rate_sublinear
    (boundedInProbability_of_limit (critical_endpointOracle_limit s)) (fun _ _ ↦ 0) hT
  intro R hR δ hδ
  let κ := δ/16
  let G n := {ω | (1/4:ℝ)≤(∑ i : Fin n,truncatedDerivative (coarseCut n)
    (1-s.obs i ω))/r n^2}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      ((tendstoInMeasure_iff_norm.mp (coarse_critical_derivative_lln s)) (1/4) (by norm_num)) (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro ω h
    change ¬(1/4:ℝ)≤(∑ i : Fin n,truncatedDerivative (coarseCut n)
      (1-s.obs i ω))/r n^2 at h
    change (1:ℝ)/4≤‖(∑ i : Fin n,truncatedDerivative (coarseCut n)
      (1-s.obs i ω))/r n^2-1/2‖
    rw [Real.norm_eq_abs,abs_of_nonpos (by linarith [lt_of_not_ge h])]
    linarith [lt_of_not_ge h]
  refine ⟨κ,by dsimp [κ]; positivity,G,hG,?_⟩
  have hcut : ∀ᶠ n in atTop,(R+δ)/r n≤coarseCut n := by
    have h := coarseCut_scaled.eventually (eventually_ge_atTop (R+δ))
    have hratio := critical_sqrt_ratio.eventually (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))
    filter_upwards [h,hratio,eventually_gt_atTop (1:ℕ)] with n hn hrn hn1
    have hnp : 0<(n:ℝ) := Nat.cast_pos.mpr (by omega)
    have hn' : 1<(n:ℝ) := by exact_mod_cast hn1
    have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos hnp (Real.log_pos hn'))
    have hN : Real.sqrt (n:ℝ)≤r n := by simpa using ((div_lt_iff₀ hr).mp hrn).le
    exact (div_le_iff₀ hr).mpr (by
      have hh := mul_le_mul_of_nonneg_right hN (coarseCut_pos n).le
      linarith only [hh,hn])
  filter_upwards [hcut,eventually_gt_atTop (1:ℕ)] with n hcut hn1
  have hn : 0<n := by omega
  have hn' : 1<(n:ℝ) := by exact_mod_cast hn1
  have hr : 0<r n := Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))
  have hsup : ∀ᵐ ω ∂P,∀ i : Fin n,0<s.obs i ω ∧ s.obs i ω<1 :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<1) (by fun_prop)).mpr
      (powerBetaLaw_support (by norm_num))
  filter_upwards [hsup,endpointOracle_root (by norm_num : (1:ℝ)<2) s hn] with ω hx hb
  intro hG hB _ t ht hf
  let b := (endpointOracle s).estimate n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hB' : |b-1|≤R/r n := by
    apply (le_div_iff₀ hr).mpr
    change |r n*(b-1)|≤R at hB
    rw [abs_mul,abs_of_pos hr] at hB
    linarith only [hB,mul_comm (r n) |b-1|]
  have hT' : |t-1|≤(R+δ)/r n := by
    have h := abs_sub_le t b 1
    change |t-b|=δ/r n at ht
    rw [ht] at h
    rw [add_div]
    linarith only [h,hB']
  have hQ := heldScale_cutoff_secant x (coarseCut_pos n) (hT'.trans hcut)
    (hB'.trans ((div_le_div_of_nonneg_right (by linarith) hr.le).trans hcut))
    hx hf hb.1
  have hGG : (1/4:ℝ)*(r n)^2≤∑ i : Fin n,truncatedDerivative (coarseCut n) (1-x i) :=
    (le_div_iff₀ (sq_pos_of_pos hr)).mp hG
  have hQ' : (r n)^2/16≤∑ i,x i/((t-x i)*(b-x i)) := by linarith only [hQ,hGG]
  rw [heldScale_score_secant x (by norm_num : (1:ℝ)<2) (fun i ↦ (hx i).1) hf hb.1 hb.2,ht]
  have h := mul_le_mul_of_nonneg_left hQ' (show 0≤((2:ℝ)-1)*(δ/r n) by positivity)
  convert h using 1
  dsimp [κ]
  field_simp [hr.ne']
  ring
/-- Transfer the width limit to the actual reported shape. -/
theorem heldScale_centered_shape_transfer {α : ℝ} (hα : 1<α)
    (X : EstimatorSequence Ω ℝ) (r : ℕ→ℝ) (hr : Tendsto r atTop atTop)
    {T : Type*} [MeasurableSpace T] {ν : Measure T} [IsProbabilityMeasure ν] {Z : T→ℝ}
    (hl : TendstoInDistribution (fun n ω ↦ r n*(-(1/α)/X.estimate n ω-1))
      atTop Z (fun _ ↦ P) ν) :
    TendstoInDistribution (fun n ω ↦ r n*(X.estimate n ω+1/α))
      atTop (fun z ↦ Z z/α) (fun _ ↦ P) ν := by
  let a n ω := -(1/α)/X.estimate n ω
  have hc : Consistent P a 1 :=
    Inference.consistent_of_tight_rate hr (boundedInProbability_of_limit hl)
  have hi : Consistent P (fun n ω ↦ (a n ω)⁻¹) 1 := by
    simpa using consistent_map_real hc (continuousAt_inv₀ (by norm_num : (1:ℝ)≠0))
  have hl' : TendstoInDistribution (fun n ω ↦ (r n*(a n ω-1))*(a n ω)⁻¹/α)
      atTop (fun z ↦ Z z/α) (fun _ ↦ P) ν := by
    simpa only [Function.comp_def,mul_one] using
      hl.continuous_comp_prodMk_of_tendstoInMeasure_const
        (g:=fun p : ℝ×ℝ ↦ p.1*p.2/α) (by fun_prop) hi
        (fun n ↦ (measurable_const.div (X.measurable_estimate n)).inv.aemeasurable)
  apply limit_of_sub_tendstoInMeasure hl'
    (fun n ↦ ((X.measurable_estimate n).add_const (1/α)).const_mul _ |>.aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    ((tendstoInMeasure_iff_norm.mp hc) (1/2) (by norm_num)) (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hw
  by_contra hh
  have ha : a n ω ≠ 0 := by
    intro hz
    apply hh
    change (1:ℝ)/2≤‖a n ω-1‖
    rw [hz]; norm_num
  have hx : X.estimate n ω ≠ 0 := by
    intro hz
    apply ha
    simp [a,hz]
  have hz : r n*(X.estimate n ω+1/α)-r n*(a n ω-1)*(a n ω)⁻¹/α=0 := by
    dsimp [a]
    field_simp [hx,show α≠0 by linarith]
    <;> ring
  change ε≤‖r n*(X.estimate n ω+1/α)-r n*(a n ω-1)*(a n ω)⁻¹/α-0‖ at hw
  rw [hz,sub_zero,norm_zero] at hw
  exact hε.not_ge hw

theorem heldScale_fractional_centered_shape_limit {α : ℝ} (hα : 1<α) (h2 : α<2)
    (s : IIDSample P (powerBetaLaw α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/α) M X) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦ endpointScale α n*(X.estimate n ω+1/α))
      atTop (fun z ↦ poissonRoot α z/α) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  apply heldScale_centered_shape_transfer hα X _ (endpointScale_tendsto_atTop (by linarith))
  apply limit_of_sub_tendstoInMeasure (endpointOracle_limit hα h2 s)
    (fun n ↦ ((measurable_const.div (X.measurable_estimate n)).sub_const 1).const_mul _ |>.aemeasurable)
  convert heldScale_fractional_centered_error hα h2 s M X hm using 1
  ext n ω
  change endpointScale α n*(-(1/α)/X.estimate n ω-1)-endpointScale α n*((endpointOracle s).estimate n ω-1)=_
  ring

theorem heldScale_critical_centered_shape_limit
    (s : IIDSample P (powerBetaLaw 2)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (1/2) M X) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*(X.estimate n ω+1/2))
      atTop (fun z : ℝ ↦ z/2) (fun _ ↦ P) (gaussianReal 0 1) := by
  apply heldScale_centered_shape_transfer (by norm_num : (1:ℝ)<2) X _ criticalRate_atTop
  apply limit_of_sub_tendstoInMeasure (critical_endpointOracle_limit s)
    (fun n ↦ ((measurable_const.div (X.measurable_estimate n)).sub_const 1).const_mul _ |>.aemeasurable)
  convert heldScale_critical_centered_error s M X hm using 1
  ext n ω
  change criticalRate n*(-(1/2)/X.estimate n ω-1)-criticalRate n*((endpointOracle s).estimate n ω-1)=_
  ring

end Asymptotics.Endpoint.GPDJoint
end
