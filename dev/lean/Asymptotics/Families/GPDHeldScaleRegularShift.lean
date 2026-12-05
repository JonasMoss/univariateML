module

public import Asymptotics.Families.GPDHeldScaleProfile
public import Asymptotics.Families.GPDHeldPositive
import all Asymptotics.Families.GPDHeldScaleProfile
import all Asymptotics.Families.GPDHeldPositive
import all Asymptotics.Threshold.JumpReduction
import all Asymptotics.Threshold.Exponential
import all Asymptotics.Threshold.JumpJoint
import all Asymptotics.Threshold.JumpScale
import all Asymptotics.Families.LomaxRegular
import all Asymptotics.Families.GPDHeldNonnegativeJoint
import all UnivariateML.Family.Endpoint
import all UnivariateML.Family.GPD
import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false
public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix InnerProductSpace
open scoped ENNReal
namespace Asymptotics.Endpoint.GPDJoint

/-- The ordinary reported shape score, including zero observations
created by random centering. -/
noncomputable def centeredRegularScore (σ ξ y : ℝ) :=
  Real.log (1+ξ*(y/σ))/ξ^2-(1+1/ξ)*(y/σ)/(1+ξ*(y/σ))

theorem centeredRegularScore_data_deriv {σ ξ y : ℝ} (hs : 0<σ) (hξ : ξ≠0)
    (hy : 0<σ+ξ*y) :
    HasDerivAt (centeredRegularScore σ ξ) ((y-σ)/(σ+ξ*y)^2) y := by
  have hp : 0<1+ξ*(y/σ) := by
    rw [show 1+ξ*(y/σ)=(σ+ξ*y)/σ by field_simp]
    exact div_pos hy hs
  have h1 := (hasDerivAt_id y).div_const σ
  have h2 := (h1.const_mul ξ).const_add 1
  have h := ((h2.log hp.ne').div_const (ξ^2)).sub
    ((h1.const_mul (1+1/ξ)).div h2 hp.ne')
  convert h using 1
  · funext x
    simp [centeredRegularScore,mul_div_assoc]
  · simp only [id_eq]
    field_simp [hs.ne',hξ,hy.ne',hp.ne']
    ring

theorem centeredRegularScore_eq_positive {σ ξ y : ℝ} (hy : 0<y) :
    centeredRegularScore σ ξ y=positiveHeldScore σ y ξ := by
  simp [centeredRegularScore,positiveHeldScore,Lomax.positiveObs,hy]

/-- A uniform bound for the data derivative on a positive-shape
neighborhood. It does not depend on the upper order statistic. -/
theorem centeredRegularScore_data_bound {σ ξ y : ℝ} (hs : 0<σ) (hξ : 0<ξ)
    (hy : 0≤y) :
    |(y-σ)/(σ+ξ*y)^2| ≤ (1+1/ξ)/σ := by
  have hd : 0<σ+ξ*y := by positivity
  rw [abs_div,abs_of_pos (sq_pos_of_pos hd)]
  apply (div_le_iff₀ (sq_pos_of_pos hd)).mpr
  have ha : |y-σ|≤y+σ := by
    rw [abs_le]
    constructor <;> linarith
  have hb : y+σ≤(1+1/ξ)*(σ+ξ*y) := by
    have h := mul_nonneg (div_nonneg hs.le hξ.le) (show 0≤(1:ℝ) by norm_num)
    field_simp [hξ.ne']
    nlinarith [mul_nonneg (mul_nonneg hξ.le hξ.le) hy,hs.le]
  have hc : (1+1/ξ)*(σ+ξ*y)≤(1+1/ξ)/σ*(σ+ξ*y)^2 := by
    rw [div_mul_eq_mul_div]
    apply (le_div_iff₀ hs).mpr
    have h := mul_le_mul_of_nonneg_left (show σ≤σ+ξ*y by linarith [mul_nonneg hξ.le hy])
      (show 0≤(1+1/ξ)*(σ+ξ*y) by positivity)
    nlinarith only [h]
  exact ha.trans (hb.trans hc)


theorem centeredRegularScore_shift_bound {σ ξ y m : ℝ} (hs : 0<σ) (hξ : 0<ξ)
    (hm : 0≤m) (hy : m≤y) :
    |centeredRegularScore σ ξ (y-m)-centeredRegularScore σ ξ y| ≤
      ((1+1/ξ)/σ)*m := by
  have hS : Convex ℝ (Icc (0:ℝ) y) := convex_Icc _ _
  have hd (z : ℝ) (hz : z∈Icc (0:ℝ) y) :
      HasDerivWithinAt (centeredRegularScore σ ξ) ((z-σ)/(σ+ξ*z)^2)
        (Icc (0:ℝ) y) z :=
    (centeredRegularScore_data_deriv hs hξ.ne' (by have := hz.1; positivity)).hasDerivWithinAt
  have hL := hS.norm_image_sub_le_of_norm_hasDerivWithin_le hd
    (fun z hz ↦ by rw [Real.norm_eq_abs]; exact centeredRegularScore_data_bound hs hξ hz.1)
    (show y∈Icc (0:ℝ) y from ⟨hm.trans hy,le_rfl⟩)
    (show y-m∈Icc (0:ℝ) y from ⟨sub_nonneg.mpr hy,by linarith⟩)
  simpa [Real.norm_eq_abs,abs_of_nonneg hm] using hL

theorem centeredRegularScore_sum_shift {n : ℕ} (x : Fin n→ℝ) {σ ξ m : ℝ}
    (hs : 0<σ) (hξ : 0<ξ) (hm : 0≤m) (hx : ∀ i,m≤x i) :
    |(∑ i,centeredRegularScore σ ξ (x i-m))-(∑ i,centeredRegularScore σ ξ (x i))|
      ≤ (n:ℝ)*((1+1/ξ)/σ)*m := by
  rw [← Finset.sum_sub_distrib]
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  calc
    _ ≤ ∑ i : Fin n, ((1+1/ξ)/σ)*m :=
      Finset.sum_le_sum fun i _ ↦ centeredRegularScore_shift_bound hs hξ hm (hx i)
    _ = _ := by simp [mul_assoc]


open Threshold
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Shape-score centering for a positive held scale is negligible uniformly
over shapes bounded away from zero, once n times the minimum is tight. -/
theorem centeredRegularScore_uniform_shift {Q : Measure ℝ}
    (s : IIDSample P Q) {σ L : ℝ} (hs : 0<σ) (hL : 0<L)
    (hsupp : ∀ᵐ x ∂Q,0≤x)
    (htight : BoundedInProbability P (fun n ω ↦ (n:ℝ)*sampleMin s n ω)) :
    ∀ ε>0, Tendsto (fun n ↦ P {ω | ¬∀ ξ≥L,
      |(∑ i : Fin n,centeredRegularScore σ ξ (s.obs i ω-sampleMin s n ω))-
        (∑ i : Fin n,centeredRegularScore σ ξ (s.obs i ω))|/(Real.sqrt n)<ε})
      atTop (𝓝 0) := by
  intro ε hε
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  obtain ⟨R,hR,hRt⟩ := htight η hη
  let C := (1+1/L)/σ
  have hC : 0<C := by dsimp [C]; positivity
  have ht : Tendsto (fun n : ℕ ↦ C*R/Real.sqrt n) atTop (𝓝 0) := by
    have h := (Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))).inv_tendsto_atTop.const_mul (C*R)
    simpa [div_eq_mul_inv] using h
  have hsupp' : ∀ᵐ ω ∂P,∀ i,0≤s.obs i ω :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0≤x) (by fun_prop)).mpr hsupp
  filter_upwards [eventually_gt_atTop (0:ℕ),hRt,ht.eventually (Iio_mem_nhds hε)] with n hn hRt hsmall
  apply (measure_mono_ae (t:={ω | R<‖(n:ℝ)*sampleMin s n ω‖}) ?_).trans hRt.le
  filter_upwards [hsupp'] with ω hx
  intro hbad
  by_contra hnot
  apply hbad
  intro ξ hξ
  let m := sampleMin s n ω
  have hm : 0≤m := by
    rw [show m=UnivariateML.Endpoint.sampleMin hn (fun i : Fin n ↦ s.obs i ω) from sampleMin_eq_fin s hn ω]
    obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn (fun i : Fin n ↦ s.obs i ω)).2
    rw [←hi]; exact hx i
  have hmin (i : Fin n) : m≤s.obs i ω := by
    rw [show m=UnivariateML.Endpoint.sampleMin hn (fun i : Fin n ↦ s.obs i ω) from sampleMin_eq_fin s hn ω]
    exact (UnivariateML.Endpoint.min_spec hn _).1 i
  have hn' : 0<(n:ℝ) := Nat.cast_pos.mpr hn
  have hR' : (n:ℝ)*m≤R := by
    have h := le_of_not_gt hnot
    simpa [m,Real.norm_eq_abs,abs_of_nonneg hm] using h
  have hscore := centeredRegularScore_sum_shift (fun i : Fin n ↦ s.obs i ω)
    hs (hL.trans_le hξ) hm hmin
  have hcoef : (1+1/ξ)/σ≤C := by
    dsimp [C]
    exact div_le_div_of_nonneg_right (add_le_add_right (one_div_le_one_div_of_le hL hξ) _) hs.le
  have hbound : (n:ℝ)*((1+1/ξ)/σ)*m≤C*R := by
    calc
      _ = ((1+1/ξ)/σ)*((n:ℝ)*m) := by ring
      _ ≤ C*((n:ℝ)*m) := mul_le_mul_of_nonneg_right hcoef (by positivity)
      _ ≤ C*R := mul_le_mul_of_nonneg_left hR' hC.le
  exact (div_le_div_of_nonneg_right (hscore.trans hbound) (Real.sqrt_nonneg _)).trans_lt hsmall


/-- The CDF of the positive-shape law throughout its interior. -/
theorem heldScalePositive_cdf {β ξ t : ℝ} (hβ : 0<β) (hξ : 0<ξ) (ht : 0≤t) :
    cdf (pareto2Law 0 β (1/ξ)) t =
      cdf (expMeasure (1/ξ)) (Real.log (1+t/β)) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hξ)
  letI : IsProbabilityMeasure (pareto2Law 0 β (1/ξ)) := by unfold pareto2Law; infer_instance
  rw [cdf_eq_real,cdf_eq_real,pareto2Law,measureReal_def,measureReal_def,
    Measure.map_apply (by fun_prop) measurableSet_Iic]
  congr 2
  ext y
  change 0+β*(Real.exp y-1)≤t ↔ y≤Real.log (1+t/β)
  rw [Real.le_log_iff_exp_le (by positivity)]
  constructor
  · intro h
    have hh := (le_div_iff₀ hβ).mpr (show (Real.exp y-1)*β≤t by linarith [mul_comm β (Real.exp y-1)])
    linarith
  · intro h
    have hh := (le_div_iff₀ hβ).mp (show Real.exp y-1≤t/β by linarith)
    linarith

theorem heldScalePositive_slope {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ) :
    Tendsto (fun t : ℝ ↦ cdf (pareto2Law 0 β (1/ξ)) (0+t)/t)
      (𝓝[>] 0) (𝓝 ((1/ξ)/β)) := by
  let g := fun t : ℝ ↦ Real.log (1+t/β)
  have hd : HasDerivAt g β⁻¹ 0 := by
    have h := (((hasDerivAt_id (0:ℝ)).div_const β).const_add 1).log (by simp)
    simpa [g,div_eq_mul_inv] using h
  have hp : ∀ᶠ t in 𝓝[>] (0:ℝ),0≤g t := by
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
    exact Real.log_nonneg (by have := div_nonneg (show 0≤t from ht.le) hβ.le; linarith)
  have h := exp_cdf_slope (one_div_pos.mpr hξ) (show g 0=0 by simp [g]) hd hp
  rw [←div_eq_mul_inv] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t ht
  rw [zero_add,heldScalePositive_cdf hβ hξ ht.le]

theorem heldScalePositive_tail_mass {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ) :
    0<(pareto2Law 0 β (1/ξ)).real (Iic (ξ*β)) ∧
    0<(pareto2Law 0 β (1/ξ)).real (Ici (3*(ξ*β))) := by
  let Q := pareto2Law 0 β (1/ξ)
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hξ)
  letI : IsProbabilityMeasure Q := by unfold Q pareto2Law; infer_instance
  let A := ξ*β
  let B := 3*A
  have hA : 0<A := mul_pos hξ hβ
  have hB : 0<B := by dsimp [B]; positivity
  have hgap : ξ*β<B-A := by dsimp [B,A] at *; linarith
  have hmassA : 0<Q.real (Iic A) := by
    rw [←cdf_eq_real,show Q=pareto2Law 0 β (1/ξ) from rfl,heldScalePositive_cdf hβ hξ hA.le,
      cdf_expMeasure_eq (one_div_pos.mpr hξ)]
    have hl : 0<Real.log (1+A/β) := Real.log_pos (by have := div_pos hA hβ; linarith)
    rw [if_pos hl.le]
    have hx : Real.exp (-(1/ξ*Real.log (1+A/β)))<1 :=
      Real.exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos (one_div_pos.mpr hξ) hl))
    linarith
  have hmassB : 0<Q.real (Ici B) := by
    apply lt_of_lt_of_le ?_ (measureReal_mono Ioi_subset_Ici_self)
    rw [←compl_Iic,probReal_compl_eq_one_sub measurableSet_Iic,←cdf_eq_real,
      show Q=pareto2Law 0 β (1/ξ) from rfl,heldScalePositive_cdf hβ hξ hB.le,
      cdf_expMeasure_eq (one_div_pos.mpr hξ)]
    have hl : 0<Real.log (1+B/β) := Real.log_pos (by have := div_pos hB hβ; linarith)
    rw [if_pos hl.le]
    linarith [Real.exp_pos (-(1/ξ*Real.log (1+B/β)))]
  exact ⟨hmassA,hmassB⟩

theorem heldScalePositive_profile {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law 0 β (1/ξ))) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (ξ*β) M X) :
    ∀ᵐ ω ∂P,∀ᶠ n in atTop,
      M.estimate n ω=sampleMin s n ω ∧ -1<X.estimate n ω ∧
      X.estimate n ω∈UnivariateML.LocScaleGPD.shapeDomain
        (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (ξ*β) ∧
      ∀ η,η∈UnivariateML.LocScaleGPD.shapeDomain
        (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (ξ*β) →
        UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (ξ*β) η ≤
          UnivariateML.GPD.logLik (fun i : Fin n ↦ s.obs i ω-sampleMin s n ω) (ξ*β) (X.estimate n ω) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr hξ)
  letI : IsProbabilityMeasure (pareto2Law 0 β (1/ξ)) := by unfold pareto2Law; infer_instance
  obtain ⟨hA,hB⟩ := heldScalePositive_tail_mass hβ hξ
  exact heldScale_random_profile (mul_pos hξ hβ) s hA hB (by linarith [mul_pos hξ hβ]) M X hm


theorem centeredRegularScore_log_deriv {σ ξ y : ℝ} (hs : 0<σ) (hξ : 0<ξ)
    (hy : 0≤y) :
    HasDerivAt (fun t ↦ UnivariateML.GPD.logDensity σ t y)
      (centeredRegularScore σ ξ y) ξ := by
  have hz : 0≤y/σ := div_nonneg hy hs.le
  have hp : 0<1+ξ*(y/σ) := by positivity
  have h1 := (hasDerivAt_id ξ).inv hξ.ne' |>.const_add 1
  have h2 := (((hasDerivAt_id ξ).mul_const (y/σ)).const_add 1).log hp.ne'
  have H := (h1.mul h2).const_sub (-Real.log σ)
  convert H.congr_of_eventuallyEq ?_ using 1
  · unfold centeredRegularScore
    simp only [id_eq,Pi.inv_apply]
    field_simp [hξ.ne',hp.ne']
    ring
  · filter_upwards [Ioi_mem_nhds hξ] with t ht
    change UnivariateML.GPD.logDensity σ t y = -Real.log σ-(1+t⁻¹)*Real.log (1+t*(y/σ))
    rw [UnivariateML.GPD.logDensity_of_ne_zero (show t≠0 from ne_of_gt ht),one_div]

theorem centeredRegularScore_profile_sign {n : ℕ} (y : Fin n→ℝ) {σ t ξ : ℝ}
    (hs : 0<σ) (ht : 0<t) (hy : ∀ i,0≤y i) {j : Fin n} (hj : σ<y j)
    (hξ : ξ∈UnivariateML.LocScaleGPD.shapeDomain y σ)
    (hm : IsMaxOn (UnivariateML.GPD.logLik y σ) (UnivariateML.LocScaleGPD.shapeDomain y σ) ξ) :
    (0<∑ i,centeredRegularScore σ t (y i) → t<ξ) ∧
    ((∑ i,centeredRegularScore σ t (y i))<0 → ξ<t) := by
  have hmem : t∈UnivariateML.LocScaleGPD.shapeDomain y σ := by
    refine ⟨by linarith,hs,fun i ↦ ⟨hy i,?_⟩⟩
    rw [if_neg (show t≠ -1 by linarith)]
    exact add_pos_of_pos_of_nonneg hs (mul_nonneg ht.le (hy i))
  apply heldScale_shape_derivative_bracket y hs hj hmem hξ hm
  unfold UnivariateML.GPD.logLik
  exact HasDerivAt.fun_sum fun i _ ↦ centeredRegularScore_log_deriv hs ht (hy i)

theorem heldScalePositive_threshold_limit {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law 0 β (1/ξ))) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (ξ*β) M X) :
    let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n:ℝ)*M.estimate n ω)
      atTop id (fun _ ↦ P) (expMeasure ((1/ξ)/β)) := by
  let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
  have H := pareto2_endpoint_limit hβ (one_div_pos.mpr hξ) s
  simp only [sub_zero] at H
  have hM (n : ℕ) : AEMeasurable (fun ω ↦ (n:ℝ)*M.estimate n ω) P :=
    ((M.measurable_estimate n).const_mul _).aemeasurable
  apply limit_of_sub_tendstoInMeasure H hM
  apply tendstoInMeasure_of_tendsto_ae
    (fun n ↦ ((hM n).sub (H.forall_aemeasurable n)).aestronglyMeasurable)
  filter_upwards [heldScalePositive_profile hβ hξ s M X hm] with ω h
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  simp only [Pi.sub_apply,hn.1,sub_self]


noncomputable def centeredRegularInfo (ξ : ℝ) := 2/((1+ξ)*(1+2*ξ))

theorem centeredRegularInfo_pos {ξ : ℝ} (hξ : 0<ξ) : 0<centeredRegularInfo ξ := by
  unfold centeredRegularInfo
  positivity

theorem heldScalePositive_law_eq {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ) :
    Lomax.reportedLaw (heldPositiveLomax (ξ*β) ξ)=pareto2Law 0 β (1/ξ) := by
  rw [← positiveLaw_eq_pareto2 hβ hξ]
  simp [heldPositiveLomax,Lomax.reportedLaw,Lomax.toPair_report,positiveLaw]

theorem heldScalePositive_score_moments {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ) :
    let Q := pareto2Law 0 β (1/ξ)
    let g := fun x ↦ positiveHeldScore (ξ*β) x ξ
    Measurable g ∧ MemLp g 2 Q ∧ (∫ x,g x ∂Q)=0 ∧ Var[g; Q]=centeredRegularInfo ξ := by
  let Q := pareto2Law 0 β (1/ξ)
  let g := fun x ↦ positiveHeldScore (ξ*β) x ξ
  let v : EuclideanSpace ℝ (Fin 1) := Held.scalar 1
  let M := heldPositiveScoreMoments (mul_pos hξ hβ) hξ
  have he : (fun x ↦ ⟪positiveHeldGradient (ξ*β) x (Held.scalar ξ),v⟫_ℝ)=g := by
    funext x
    simp [positiveHeldGradient,Held.scalar,v,g,PiLp.inner_apply,Fin.sum_univ_one]
  have hLp := M.square_integrable v
  have hm := M.centered v
  have hv := M.variance v
  rw [he,heldScalePositive_law_eq hβ hξ] at hLp hm hv
  refine ⟨?_,hLp,hm,hv.trans ?_⟩
  · unfold positiveHeldScore
    have h := Lomax.measurable_positiveObs
    fun_prop
  · rw [PiLp.inner_apply,Fin.sum_univ_one]
    have hv0 : v 0=1 := rfl
    rw [show (Matrix.toEuclideanCLM (𝕜:=ℝ) (heldPositiveInfo ξ) v) 0 =
      (heldPositiveInfo ξ *ᵥ v.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0]
    simp [heldPositiveInfo,centeredRegularInfo,Matrix.mulVec,dotProduct,Fin.sum_univ_one,hv0,v,Held.scalar]


theorem heldScalePositive_second_mean {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ) :
    (∫ x,positiveHeldSecond (ξ*β) x ξ ∂pareto2Law 0 β (1/ξ))= -centeredRegularInfo ξ := by
  have h := positiveHeldMeanHessian (mul_pos hξ hβ) hξ
  rw [heldScalePositive_law_eq hβ hξ] at h
  change (∫ x,positiveHeldSecond (ξ*β) x ξ • ContinuousLinearMap.id ℝ (EuclideanSpace ℝ (Fin 1))
    ∂pareto2Law 0 β (1/ξ))= _ at h
  rw [integral_smul_const] at h
  have hv := congrArg (fun A : EuclideanSpace ℝ (Fin 1) →L[ℝ] EuclideanSpace ℝ (Fin 1) ↦
    (A (Held.scalar 1)) 0) h
  change (∫ x,positiveHeldSecond (ξ*β) x ξ ∂pareto2Law 0 β (1/ξ))*1 =
    -(Matrix.toEuclideanCLM (𝕜:=ℝ) (heldPositiveInfo ξ) (Held.scalar 1)) 0 at hv
  rw [show (Matrix.toEuclideanCLM (𝕜:=ℝ) (heldPositiveInfo ξ) (Held.scalar 1)) 0 =
    (heldPositiveInfo ξ *ᵥ (Held.scalar 1).ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) 0] at hv
  simpa [heldPositiveInfo,centeredRegularInfo,Matrix.mulVec,dotProduct,Held.scalar] using hv

/-- A deterministic shrinking neighborhood, on which every empirical
uncentered score derivative is within the chosen tolerance of -I.
The event is controlled by the uniform strong law on a compact interval. -/
theorem heldScalePositive_second_uniform {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law 0 β (1/ξ))) {ε : ℝ} (hε : 0<ε) :
    ∃ δ : ℝ, 0<δ ∧ δ≤ξ/2 ∧
      Tendsto (fun n ↦ P {ω | ¬∀ t∈Icc (ξ-δ) (ξ+δ),
        |empiricalMean s (fun x ↦ positiveHeldSecond (ξ*β) x t) n ω+
          centeredRegularInfo ξ|<ε}) atTop (𝓝 0) := by
  let σ := ξ*β
  have hs : 0<σ := mul_pos hξ hβ
  let Q := pareto2Law 0 β (1/ξ)
  letI : IsProbabilityMeasure (pareto2Law 0 β (1/ξ)) := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let K := Icc (ξ/2) (3*ξ/2)
  have hk : ξ∈K := ⟨by linarith,by linarith⟩
  letI : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
  letI : Nonempty K := ⟨⟨ξ,hk⟩⟩
  let f (x : ℝ) (t : K) := positiveHeldSecond σ x t
  let E x := (16/ξ^3)*(Real.log (1+ξ*(Lomax.positiveObs x/σ))+Real.log (3/2))+
        16/ξ^3+(1+2/ξ)*(2/ξ)^2
  have hE : Integrable E Q := by
    have h := (positiveHeldLogMoment hs hξ).1
    rw [heldScalePositive_law_eq hβ hξ] at h
    exact (((h.add (integrable_const _)).const_mul _).add (integrable_const _)).add (integrable_const _)
  have hfc (x : ℝ) : Continuous (f x) := by
    apply continuous_iff_continuousAt.mpr
    intro t
    have ht : 0<(t:ℝ) := (half_pos hξ).trans_le t.2.1
    have hy := Lomax.positiveObs_pos x
    have hp : 0<1+(t:ℝ)*(Lomax.positiveObs x/σ) := by positivity
    unfold f positiveHeldSecond
    fun_prop (disch := positivity)
  have hfm (t : K) : Measurable (fun x ↦ f x t) := by
    unfold f positiveHeldSecond
    have h := Lomax.measurable_positiveObs
    fun_prop
  have hb (x : ℝ) (t : K) : ‖f x t‖≤E x := by
    rw [Real.norm_eq_abs]
    exact positiveHeldSecond_bound hs hξ t.2.1 t.2.2 x
  let M (t : K) := ∫ x,f x t ∂Q
  have hMc : Continuous M := continuous_of_dominated (bound:=E)
    (fun t ↦ (hfm t).aestronglyMeasurable) (fun t ↦ ae_of_all _ fun x ↦ hb x t)
    hE (ae_of_all _ hfc)
  have hM0 : M ⟨ξ,hk⟩= -centeredRegularInfo ξ := heldScalePositive_second_mean hβ hξ
  obtain ⟨δ0,hδ0,hδ0p⟩ := Metric.mem_nhds_iff.mp
    (hMc.continuousAt (Metric.ball_mem_nhds (M ⟨ξ,hk⟩) (show 0<ε/2 by positivity)))
  let δ := min (δ0/2) (ξ/2)
  have hδ : 0<δ := lt_min (by positivity) (by positivity)
  refine ⟨δ,hδ,min_le_right _ _,?_⟩
  let v (x : ℝ) : C(K,ℝ) := ⟨f x,hfc x⟩
  let w : C(K,ℝ) := ⟨M,hMc⟩
  let D n ω := empiricalMean s v n ω-w
  let G n := {ω | ‖D n ω‖<ε/2}
  have hv : Measurable v := ContinuousMap.measurable_iff_eval.mpr hfm
  have hd (n : ℕ) : AEMeasurable (D n) P :=
    ((Finset.aemeasurable_fun_sum _ fun i _ ↦ hv.comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹).sub_const w
  have hG (n : ℕ) : NullMeasurableSet (G n) P := nullMeasurableSet_lt (hd n).norm aemeasurable_const
  have heval (n : ℕ) (ω : Ω) (t : K) : D n ω t=empiricalMean s (fun x ↦ f x t) n ω-M t := by
    let ev : C(K,ℝ) →L[ℝ] ℝ := ContinuousMap.evalCLM ℝ t
    change ev (empiricalMean s v n ω-w)=_
    rw [empiricalMean, map_sub,map_smul,map_sum]
    rfl
  have hu := s.uniform_strong_law hfc hfm hE hb
  have hev : ∀ᵐ ω ∂P,∀ᶠ n in atTop,ω∈G n := by
    filter_upwards [hu] with ω hω
    filter_upwards [hω (ε/4) (by positivity)] with n hn
    exact ((ContinuousMap.norm_le _ (by positivity : 0≤ε/4)).mpr
      (fun t ↦ by rw [heval]; exact (hn t).le)).trans_lt (by linarith)
  have ht := tendsto_measure_compl_of_ae_eventually
    (G:=fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
    (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) (by
      have heq : ∀ᵐ ω ∂P,∀ n,(ω∈toMeasurable P (G n)ᶜ)↔ω∈(G n)ᶜ :=
        ae_all_iff.mpr fun n ↦ (hG n).compl.toMeasurable_ae_eq
      filter_upwards [hev,heq] with ω hh he
      filter_upwards [hh] with n hn
      exact fun hbad ↦ (he n).mp hbad hn)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hω
  by_contra hn
  have hgood : ω∈G n := by
    by_contra h; exact hn (by rw [compl_compl]; exact subset_toMeasurable P _ h)
  apply hω
  intro t ht
  have htK : t∈K := by
    have hh : δ≤ξ/2 := min_le_right _ _
    exact ⟨by linarith [ht.1],by linarith [ht.2]⟩
  let q : K := ⟨t,htK⟩
  have hnear : q∈Metric.ball (⟨ξ,hk⟩:K) δ0 := by
    change |t-ξ|<δ0
    rw [abs_lt]
    have hh : δ≤δ0/2 := min_le_left _ _
    constructor <;> linarith [ht.1,ht.2]
  have hM : |M q+centeredRegularInfo ξ|<ε/2 := by
    have h := hδ0p hnear
    change dist (M q) (M ⟨ξ,hk⟩)<ε/2 at h
    rwa [Real.dist_eq,hM0,sub_neg_eq_add] at h
  have hD : |empiricalMean s (fun x ↦ f x q) n ω-M q|<ε/2 := by
    rw [←Real.norm_eq_abs,←heval]
    exact (ContinuousMap.norm_coe_le_norm _ q).trans_lt hgood
  change |empiricalMean s (fun x ↦ f x q) n ω+centeredRegularInfo ξ|<ε
  have h := abs_add_le (empiricalMean s (fun x ↦ f x q) n ω-M q) (M q+centeredRegularInfo ξ)
  rw [show empiricalMean s (fun x ↦ f x q) n ω-M q+(M q+centeredRegularInfo ξ)=
      empiricalMean s (fun x ↦ f x q) n ω+centeredRegularInfo ξ by ring] at h
  linarith only [h,hD,hM]


theorem heldScalePositive_score_secant {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {σ ξ δ e t J : ℝ} (hs : 0<σ) (hξ : 0<ξ) (hδ : 0≤δ) (hδ' : δ≤ξ/2)
    (ht : t∈Icc (ξ-δ) (ξ+δ))
    (hclose : ∀ v∈Icc (ξ-δ) (ξ+δ), |(∑ i,positiveHeldSecond σ (x i) v)/(n:ℝ)+J|≤e) :
    |((∑ i,positiveHeldScore σ (x i) t)-(∑ i,positiveHeldScore σ (x i) ξ))/(n:ℝ)+J*(t-ξ)|≤
      e*|t-ξ| := by
  let K := Icc (ξ-δ) (ξ+δ)
  let f v := (∑ i,positiveHeldScore σ (x i) v)/(n:ℝ)+J*v
  have hder (v : ℝ) (hv : v∈K) :
      HasDerivWithinAt f ((∑ i,positiveHeldSecond σ (x i) v)/(n:ℝ)+J) K v := by
    have hvp : 0<v := by linarith [hv.1]
    have h := HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ positiveHeldScore_deriv hs hvp (x i))
    have H := ((h.div_const (n:ℝ)).add ((hasDerivAt_id v).const_mul J)).hasDerivWithinAt (s:=K)
    convert H using 1
    · funext t; rfl
    · simp
  have hK : Convex ℝ K := convex_Icc (ξ-δ) (ξ+δ)
  have hL := hK.norm_image_sub_le_of_norm_hasDerivWithin_le hder
    (fun v hv ↦ by rw [Real.norm_eq_abs]; exact hclose v hv)
    (show ξ∈K from ⟨by linarith,by linarith⟩) ht
  rw [Real.norm_eq_abs,Real.norm_eq_abs] at hL
  have he : f t-f ξ=((∑ i,positiveHeldScore σ (x i) t)-(∑ i,positiveHeldScore σ (x i) ξ))/(n:ℝ)+J*(t-ξ) := by
    dsimp [f]; ring
  rwa [he] at hL

/-- Finite-sample bracketing around the uncentered score oracle,
under explicit empirical error bounds. -/
theorem heldScalePositive_oracle_bracket {n : ℕ} (hn : 0<n) (x : Fin n→ℝ)
    {σ ξ δ e m J Z τ : ℝ} (hs : 0<σ) (hξ : 0<ξ) (hδ : 0≤δ) (hδ' : δ≤ξ/2)
    (hJ : 0<J) (hτ : 0<τ) (hm : 0≤m) (hx : ∀ i,0<x i ∧ m≤x i)
    {j : Fin n} (hj : σ<x j-m)
    {q : ℝ} (hq : q∈UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) σ)
    (hmax : IsMaxOn (UnivariateML.GPD.logLik (fun i ↦ x i-m) σ)
      (UnivariateML.LocScaleGPD.shapeDomain (fun i ↦ x i-m) σ) q)
    (hZ : Z=(∑ i,positiveHeldScore σ (x i) ξ)/(Real.sqrt n)/J)
    (ht : (|Z|+τ)/Real.sqrt n≤δ)
    (he : e*(|Z|+τ)<J*τ/2)
    (hclose : ∀ v∈Icc (ξ-δ) (ξ+δ), |(∑ i,positiveHeldSecond σ (x i) v)/(n:ℝ)+J|≤e)
    (hshift : ∀ v≥ξ/2,
      |(∑ i,centeredRegularScore σ v (x i-m))-(∑ i,centeredRegularScore σ v (x i))|/Real.sqrt n < J*τ/2) :
    |Real.sqrt n*(q-ξ)-Z|<τ := by
  let r := Real.sqrt n
  have hr : 0<r := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hr2 : r^2=(n:ℝ) := Real.sq_sqrt (Nat.cast_nonneg _)
  let l := ξ+(Z-τ)/r
  let u := ξ+(Z+τ)/r
  have hmem (v : ℝ) (hv : |v|≤|Z|+τ) : ξ+v/r∈Icc (ξ-δ) (ξ+δ) := by
    have hh := (div_le_div_of_nonneg_right hv hr.le).trans ht
    rw [←abs_of_pos hr,←abs_div] at hh
    exact ⟨by linarith [(abs_le.mp hh).1],by linarith [(abs_le.mp hh).2]⟩
  have hml := hmem (Z-τ) ((abs_sub _ _).trans (by rw [abs_of_pos hτ]))
  have hmu := hmem (Z+τ) ((abs_add_le _ _).trans (by rw [abs_of_pos hτ]))
  have hscore (v : ℝ) (hv : |v|≤|Z|+τ) :
      |(∑ i,centeredRegularScore σ (ξ+v/r) (x i-m))/r-(J*Z-J*v)|<J*τ := by
    let t := ξ+v/r
    have htK := hmem v hv
    have htp : ξ/2≤t := by linarith [htK.1]
    have hh := heldScalePositive_score_secant hn x hs hξ hδ hδ' htK hclose
    have ht' : t-ξ=v/r := by dsimp [t]; ring
    rw [ht'] at hh
    have hZ' : (∑ i,positiveHeldScore σ (x i) ξ)/r=J*Z := by
      dsimp [r] at *
      rw [hZ]
      field_simp
    have hrewrite :
        r*(((∑ i,positiveHeldScore σ (x i) t)-(∑ i,positiveHeldScore σ (x i) ξ))/(n:ℝ)+J*(v/r)) =
          (∑ i,positiveHeldScore σ (x i) t)/r-J*Z+J*v := by
      rw [←hZ']
      rw [←hr2]
      field_simp [hr.ne']
    -- use the original positive factor rather than rewriting the scalar r
    have h1' : |r*(((∑ i,positiveHeldScore σ (x i) t)-(∑ i,positiveHeldScore σ (x i) ξ))/(n:ℝ)+J*(v/r))|≤
        e*|v| := by
      rw [abs_mul,abs_of_pos hr]
      calc
        _ ≤ r*(e*|v/r|) := mul_le_mul_of_nonneg_left hh hr.le
        _ = _ := by rw [abs_div,abs_of_pos hr]; field_simp
    rw [hrewrite] at h1'
    have he0 : 0≤e := (abs_nonneg _).trans (hclose ξ ⟨by linarith,by linarith⟩)
    have h1small := (h1'.trans (mul_le_mul_of_nonneg_left hv he0)).trans_lt he
    have hshift' := hshift t htp
    have heq : (∑ i,centeredRegularScore σ t (x i))=∑ i,positiveHeldScore σ (x i) t :=
      Finset.sum_congr rfl fun i _ ↦ centeredRegularScore_eq_positive (hx i).1
    rw [heq] at hshift'
    change |(∑ i,centeredRegularScore σ t (x i-m))-(∑ i,positiveHeldScore σ (x i) t)|/r < J*τ/2 at hshift'
    rw [←abs_of_pos hr,←abs_div] at hshift'
    have htri := abs_add_le
      (((∑ i,centeredRegularScore σ t (x i-m))-(∑ i,positiveHeldScore σ (x i) t))/r)
      ((∑ i,positiveHeldScore σ (x i) t)/r-J*Z+J*v)
    have heq' : ((∑ i,centeredRegularScore σ t (x i-m))-(∑ i,positiveHeldScore σ (x i) t))/r+
      ((∑ i,positiveHeldScore σ (x i) t)/r-J*Z+J*v) =
      (∑ i,centeredRegularScore σ t (x i-m))/r-(J*Z-J*v) := by ring
    rw [heq'] at htri
    exact htri.trans_lt (by linarith)
  have hsl := hscore (Z-τ) ((abs_sub _ _).trans (by rw [abs_of_pos hτ]))
  have hsu := hscore (Z+τ) ((abs_add_le _ _).trans (by rw [abs_of_pos hτ]))
  have hlpos : 0<l := by linarith [hml.1]
  have hupos : 0<u := by linarith [hmu.1]
  have hlscore : 0<∑ i,centeredRegularScore σ l (x i-m) := by
    have h := (abs_lt.mp hsl).1
    change -(J*τ)<(∑ i,centeredRegularScore σ l (x i-m))/r-(J*Z-J*(Z-τ)) at h
    have hh := (lt_div_iff₀ hr).mp (show (0:ℝ)<(∑ i,centeredRegularScore σ l (x i-m))/r by linarith)
    simpa using hh
  have huscore : (∑ i,centeredRegularScore σ u (x i-m))<0 := by
    have h := (abs_lt.mp hsu).2
    change (∑ i,centeredRegularScore σ u (x i-m))/r-(J*Z-J*(Z+τ))<J*τ at h
    have hh := (div_lt_iff₀ hr).mp (show (∑ i,centeredRegularScore σ u (x i-m))/r<0 by linarith)
    simpa using hh
  have hlow := (centeredRegularScore_profile_sign (fun i ↦ x i-m) hs hlpos
    (fun i ↦ sub_nonneg.mpr (hx i).2) hj hq hmax).1 hlscore
  have hhigh := (centeredRegularScore_profile_sign (fun i ↦ x i-m) hs hupos
    (fun i ↦ sub_nonneg.mpr (hx i).2) hj hq hmax).2 huscore
  rw [abs_lt]
  have h1 := (div_lt_iff₀ hr).mp (show (Z-τ)/r<q-ξ by dsimp [l] at hlow; linarith)
  have h2 := (lt_div_iff₀ hr).mp (show q-ξ<(Z+τ)/r by dsimp [u] at hhigh; linarith)
  exact ⟨by nlinarith only [h1],by nlinarith only [h2]⟩


noncomputable def heldScalePositiveInfluence (β ξ x : ℝ) :=
  (centeredRegularInfo ξ)⁻¹*positiveHeldScore (ξ*β) x ξ

theorem heldScalePositive_influence_moments {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ) :
    let Q := pareto2Law 0 β (1/ξ)
    let g := heldScalePositiveInfluence β ξ
    Measurable g ∧ MemLp g 2 Q ∧ (∫ x,g x ∂Q)=0 ∧ Var[g;Q]=(centeredRegularInfo ξ)⁻¹ := by
  obtain ⟨hm,h2,hmean,hvar⟩ := heldScalePositive_score_moments hβ hξ
  let J := centeredRegularInfo ξ
  have hJ : 0<J := centeredRegularInfo_pos hξ
  refine ⟨hm.const_mul _,h2.const_mul _,?_,?_⟩
  · unfold heldScalePositiveInfluence
    rw [integral_const_mul,hmean,mul_zero]
  · unfold heldScalePositiveInfluence
    rw [variance_const_mul,hvar]
    change J⁻¹^2*J=J⁻¹
    field_simp [hJ.ne']

theorem heldScalePositive_influence_clt {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law 0 β (1/ξ))) :
    TendstoInDistribution (normalizedScore s (heldScalePositiveInfluence β ξ))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((centeredRegularInfo ξ)⁻¹).toNNReal) := by
  obtain ⟨hg,h2,hm,hv⟩ := heldScalePositive_influence_moments hβ hξ
  let g := heldScalePositiveInfluence β ξ
  let Y i ω := g (s.obs i ω)
  have hmean : (∫ ω,Y 0 ω ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hvar : Var[Y 0;P]=(centeredRegularInfo ξ)⁻¹ := by
    change Var[g∘s.obs 0;P]=_
    rw [←variance_map hg.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq,hv]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[Y 0;P].toNNReal)
      (gaussianReal 0 ((centeredRegularInfo ξ)⁻¹).toNNReal) :=
    ⟨measurable_id.aemeasurable,by simp [hvar]⟩
  have H := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)) (fun i ↦ (s.identDistrib i 0).comp hg)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹*
    (∑ i∈Finset.range n,Y i ω-(n:ℝ)*(∫ ω,Y 0 ω ∂P))) atTop id (fun _ ↦ P) _ at H
  rw [hmean] at H
  refine H.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,Y,g,smul_eq_mul]

theorem heldScale_aemeasurable_sampleMax {Q : Measure ℝ} (s : IIDSample P Q) (n : ℕ) :
    AEMeasurable (sampleMax s n) P := by
  unfold sampleMax
  exact (aemeasurable_sampleMin (reflectedSample s) n).neg

theorem heldScalePositive_linearization {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law 0 β (1/ξ))) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (ξ*β) M X) :
    TendstoInMeasure P (fun n ω ↦ rootNError X.estimate ξ n ω-
      normalizedScore s (heldScalePositiveInfluence β ξ) n ω) atTop (fun _ ↦ 0) := by
  let σ := ξ*β
  let J := centeredRegularInfo ξ
  have hs : 0<σ := mul_pos hξ hβ
  have hJ : 0<J := centeredRegularInfo_pos hξ
  let Q := pareto2Law 0 β (1/ξ)
  letI : IsProbabilityMeasure (pareto2Law 0 β (1/ξ)) := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  let Z := normalizedScore s (heldScalePositiveInfluence β ξ)
  have hZ := boundedInProbability_of_limit (heldScalePositive_influence_clt hβ hξ s)
  have hsup : ∀ᵐ x ∂Q,0<x := by
    change ∀ᵐ x ∂pareto2Law 0 β (1/ξ),0<x
    rw [←heldScalePositive_law_eq hβ hξ]
    exact Lomax.law_support (1/ξ,ξ/(ξ*β))
  have hobs : ∀ᵐ ω ∂P,∀ i,0<s.obs i ω :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p:=fun x ↦ 0<x) (by fun_prop)).mpr hsup
  let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
  have hmin := pareto2_endpoint_limit hβ (one_div_pos.mpr hξ) s
  simp only [sub_zero] at hmin
  have hshift := centeredRegularScore_uniform_shift s hs (half_pos hξ)
    (hsup.mono fun x hx ↦ hx.le) (boundedInProbability_of_limit hmin)
  obtain ⟨hA,hB⟩ := heldScalePositive_tail_mass hβ hξ
  have hspanAE := heldScale_span_eventually s hA hB (show σ<3*σ-σ by linarith)
  let spanBad (n : ℕ) := {ω | ¬σ<sampleMax s n ω-sampleMin s n ω}
  have hspan : Tendsto (fun n ↦ P (spanBad n)) atTop (𝓝 0) := by
    let G n := {ω | σ<sampleMax s n ω-sampleMin s n ω}
    have hG (n : ℕ) : NullMeasurableSet (G n) P :=
      nullMeasurableSet_lt aemeasurable_const ((heldScale_aemeasurable_sampleMax s n).sub (aemeasurable_sampleMin s n))
    have h := tendsto_measure_compl_of_ae_eventually
      (G:=fun n ↦ (toMeasurable P (G n)ᶜ)ᶜ)
      (fun n ↦ (measurableSet_toMeasurable P (G n)ᶜ).compl) (by
        have heq : ∀ᵐ ω ∂P,∀ n,(ω∈toMeasurable P (G n)ᶜ)↔ω∈(G n)ᶜ :=
          ae_all_iff.mpr fun n ↦ (hG n).compl.toMeasurable_ae_eq
        filter_upwards [hspanAE,heq] with ω hh he
        filter_upwards [hh] with n hn
        exact fun hbad ↦ (he n).mp hbad hn)
    simpa only [compl_compl,measure_toMeasurable,spanBad,G,compl_setOf] using h
  rw [tendstoInMeasure_iff_norm]
  intro τ hτ
  rw [ENNReal.tendsto_nhds_zero]
  intro η hη
  have hη2 : 0<η/2 := ENNReal.half_pos hη.ne'
  have hη4 : 0<(η/2)/2 := ENNReal.half_pos hη2.ne'
  obtain ⟨R,hR,hRt⟩ := hZ ((η/2)/2) hη4
  let e := J*τ/(4*(R+τ))
  have he : 0<e := by dsimp [e]; positivity
  obtain ⟨δ,hδ,hδ',hH⟩ := heldScalePositive_second_uniform hβ hξ s he
  have hshift' := hshift (J*τ/2) (by positivity)
  have hr := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hr' : ∀ᶠ n : ℕ in atTop,(R+τ)/Real.sqrt n≤δ := by
    filter_upwards [hr.eventually (eventually_gt_atTop ((R+τ)/δ)),
      eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hp : 0<Real.sqrt n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    apply (div_le_iff₀ hp).mpr
    change (R+τ)/δ < Real.sqrt (n:ℝ) at hn
    have h := (div_lt_iff₀ hδ).mp hn
    exact (by simpa only [mul_comm] using h.le)
  filter_upwards [eventually_gt_atTop (0:ℕ),hRt,hr',
    hH.eventually (Iio_mem_nhds hη4),hshift'.eventually (Iio_mem_nhds hη4),
    hspan.eventually (Iio_mem_nhds hη4)] with n hn hRt hsmall hH' hshift' hspan'
  let B1 := {ω | R<‖Z n ω‖}
  let B2 := {ω | ¬∀ t∈Icc (ξ-δ) (ξ+δ),
        |empiricalMean s (fun x ↦ positiveHeldSecond σ x t) n ω+J|<e}
  let B3 := {ω | ¬∀ v≥ξ/2,
      |(∑ i : Fin n,centeredRegularScore σ v (s.obs i ω-sampleMin s n ω))-
        (∑ i : Fin n,centeredRegularScore σ v (s.obs i ω))|/Real.sqrt n<J*τ/2}
  have hsub : {ω | τ≤‖rootNError X.estimate ξ n ω-Z n ω-0‖} ≤ᵐ[P]
      (B1∪B2)∪(B3∪spanBad n) := by
    filter_upwards [hm n hn,hobs] with ω hf hx
    intro hfail
    by_contra hbad
    have hg : ω∉B1 ∧ ω∉B2 ∧ ω∉B3 ∧ ω∉spanBad n := by
      simpa only [mem_union,not_or,and_assoc] using hbad
    let x : Fin n→ℝ := fun i ↦ s.obs i ω
    let m := sampleMin s n ω
    have hspan'': σ<sampleMax s n ω-m := by
      exact not_not.mp hg.2.2.2
    have hfit := heldScale_min_profile hn hs s ω hspan'' hf.1 hf.2
    have hm' : m=UnivariateML.Endpoint.sampleMin hn x := sampleMin_eq_fin s hn ω
    have hmin' : ∀ i,m≤x i := by rw [hm']; exact (UnivariateML.Endpoint.min_spec hn x).1
    have hm0 : 0≤m := by
      obtain ⟨i,hi⟩ := (UnivariateML.Endpoint.min_spec hn x).2
      rw [hm',←hi]
      exact (hx i).le
    obtain ⟨j,hj⟩ := (UnivariateML.Endpoint.max_spec hn x).2
    have hj' : σ<x j-m := by
      rw [hj,←sampleMax_eq_fin s hn ω]; exact hspan''
    have hZb : |Z n ω|≤R := le_of_not_gt hg.1
    have hZe : Z n ω=(∑ i,positiveHeldScore σ (x i) ξ)/Real.sqrt n/J := by
      unfold Z normalizedScore heldScalePositiveInfluence
      rw [←Fin.sum_univ_eq_sum_range,←Finset.mul_sum]
      change (Real.sqrt n)⁻¹*(J⁻¹*∑ i,positiveHeldScore σ (x i) ξ)=_
      ring
    have hsmall' : (|Z n ω|+τ)/Real.sqrt n≤δ :=
      (div_le_div_of_nonneg_right (by linarith [hZb]) (Real.sqrt_nonneg _)).trans hsmall
    have hesmall : e*(|Z n ω|+τ)<J*τ/2 := by
      calc
        _ ≤ e*(R+τ) := mul_le_mul_of_nonneg_left (by linarith [hZb]) he.le
        _ = J*τ/4 := by dsimp [e]; field_simp
        _ < _ := by nlinarith only [mul_pos hJ hτ]
    have hclose : ∀ v∈Icc (ξ-δ) (ξ+δ),|(∑ i,positiveHeldSecond σ (x i) v)/(n:ℝ)+J|≤e := by
      intro v hv
      have hh := (not_not.mp hg.2.1) v hv
      unfold empiricalMean at hh
      rw [←Fin.sum_univ_eq_sum_range] at hh
      change |(n:ℝ)⁻¹*(∑ i,positiveHeldSecond σ (x i) v)+J|<e at hh
      rw [div_eq_mul_inv,mul_comm]
      exact hh.le
    have hh := heldScalePositive_oracle_bracket hn x hs hξ hδ.le hδ' hJ hτ hm0
      (fun i ↦ ⟨hx i,hmin' i⟩) hj' hfit.2.2.1 hfit.2.2.2 hZe hsmall' hesmall hclose
      (not_not.mp hg.2.2.1)
    exact (not_lt_of_ge hfail) (by simpa [rootNError,Real.norm_eq_abs] using hh)
  exact (measure_mono_ae hsub).trans ((measure_union_le _ _).trans
    (by
      have h12 := (measure_union_le (μ:=P) B1 B2).trans
        (add_le_add hRt.le hH'.le)
      have h34 := (measure_union_le (μ:=P) B3 (spanBad n)).trans
        (add_le_add hshift'.le hspan'.le)
      simpa only [ENNReal.add_halves] using add_le_add h12 h34))


/-- Positive-shape part of the regular held-scale row: actual threshold
and actual reported shape, jointly and independently in physical units. -/
theorem heldScalePositive_centered_joint {β ξ : ℝ} (hβ : 0<β) (hξ : 0<ξ)
    (s : IIDSample P (pareto2Law 0 β (1/ξ))) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (ξ*β) M X) :
    let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n:ℝ)*M.estimate n ω,rootNError X.estimate ξ n ω))
      atTop id (fun _ ↦ P)
      ((expMeasure ((1/ξ)/β)).prod (gaussianReal 0 ((centeredRegularInfo ξ)⁻¹).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure (div_pos (one_div_pos.mpr hξ) hβ)
  obtain ⟨hg,h2,hmean,hvar⟩ := heldScalePositive_influence_moments hβ hξ
  have H := jump_scalar_influence_joint s (div_pos (one_div_pos.mpr hξ) hβ)
    (heldScalePositive_slope hβ hξ) (heldScalePositiveInfluence β ξ) hg h2 hmean X
    (heldScalePositive_linearization hβ hξ s M X hm)
  rw [hvar] at H
  have H' := H.2
  simp only [sub_zero] at H'
  have hM (n : ℕ) : AEMeasurable (fun ω ↦ (n:ℝ)*M.estimate n ω) P :=
    ((M.measurable_estimate n).const_mul _).aemeasurable
  have hX (n : ℕ) : AEMeasurable (fun ω ↦ rootNError X.estimate ξ n ω) P := by
    unfold rootNError
    exact ((X.measurable_estimate n).sub_const ξ |>.const_smul (Real.sqrt n)).aemeasurable
  apply limit_of_sub_tendstoInMeasure H' (fun n ↦ (hM n).prodMk (hX n))
  apply tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (((hM n).prodMk (hX n)).sub (H'.forall_aemeasurable n)).aestronglyMeasurable)
  filter_upwards [heldScalePositive_profile hβ hξ s M X hm] with ω h
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  simp [hn.1]

end Asymptotics.Endpoint.GPDJoint
end
