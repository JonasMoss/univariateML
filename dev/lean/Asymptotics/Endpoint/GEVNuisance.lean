module

public import Asymptotics.Endpoint.GEVOracle

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem restricted_concave_mle_limit {X Ω' : Type*} [MeasurableSpace X] [MeasurableSpace Ω']
    {ν : Measure X} {Q : Measure Ω'} [IsProbabilityMeasure Q] {Z : Ω' → Nuisance}
    {sample : IIDSample P ν} {parameter : InteriorPoint Nuisance}
    (H : ConcaveLikelihoodLocal sample parameter) (K : Set Nuisance)
    (hK : Convex ℝ K) (hsub : K ⊆ parameter.domain) (htruth : parameter.truth ∈ interior K)
    (m : EstimatorSequence Ω Nuisance)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ K ∧
      IsMaxOn (sampleLogLikelihood sample H.logDensity n ω) K (m.estimate n ω))})
      atTop (𝓝 0))
    (hCLT : TendstoInDistribution
      (fun n ω ↦ H.inverseHessian (normalizedScore sample H.score n ω)) atTop Z (fun _ ↦ P) Q) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        H.inverseHessian (normalizedScore sample H.score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧
      TendstoInDistribution (rootNError m.estimate parameter.truth) atTop Z (fun _ ↦ P) Q := by
  let t := parameter.truth
  let a (n : ℕ) : Nuisance →ᵃ[ℝ] Nuisance :=
    { toFun := fun h ↦ t + (Real.sqrt (n : ℝ))⁻¹ • h
      linear := (Real.sqrt (n : ℝ))⁻¹ • LinearMap.id
      map_vadd' := by intro x y; simp [smul_add, add_left_comm] }
  let ℓ := sampleLogLikelihood sample H.logDensity
  let A (n : ℕ) (ω : Ω) (h : Nuisance) := ℓ n ω t - ℓ n ω (a n h)
  let u := normalizedScore sample H.score
  let b (n : ℕ) (ω : Ω) := H.inverseHessian (u n ω)
  let D (n : ℕ) := a n ⁻¹' K
  let L (n : ℕ) (ω : Ω) : Nuisance →ₗ[ℝ] ℝ := -(innerSL ℝ (u n ω)).toLinearMap
  have hb := boundedInProbability_of_limit hCLT
  have hA (n : ℕ) (ω : Ω) : ConvexOn ℝ (D n) (A n ω) := by
    have hconc (s : Finset ℕ) : ConcaveOn ℝ (D n)
        (fun h ↦ ∑ i ∈ s, H.logDensity (sample.obs i ω) (a n h)) := by
      classical
      induction s using Finset.induction_on with
      | empty =>
        have hc := ((H.concave (sample.obs 0 ω)).subset hsub hK).comp_affineMap (a n)
        simpa only [Finset.sum_empty] using (concaveOn_const (c := (0 : ℝ)) hc.1)
      | insert i s hi ih =>
        apply ((((H.concave (sample.obs i ω)).subset hsub hK).comp_affineMap (a n)).add ih).congr
        intro h _
        simp only [Pi.add_apply, Function.comp_apply, Finset.sum_insert hi]
    exact ((hconc (Finset.range n)).neg.add_const (ℓ n ω t)).congr
      (fun h _ ↦ by simp [A, ℓ, sampleLogLikelihood, sub_eq_add_neg, add_comm])
  have hpoint (h : Nuisance) : TendstoInMeasure P (fun n ω ↦ A n ω h - L n ω h)
      atTop (fun _ ↦ H.quadratic h) := by
    simpa [A, L, a, ℓ, sampleLogLikelihood, u, normalizedScore, Finset.sum_sub_distrib, t,
      inner_smul_left, sum_inner] using H.pointwise h
  have hgrowth (n : ℕ) (ω : Ω) (h : Nuisance) :
      H.curvature * ‖h - b n ω‖ ^ 2 ≤
        H.quadratic h + L n ω h - (H.quadratic (b n ω) + L n ω (b n ω)) := by
    simpa [L, b, sub_eq_add_neg] using H.growth (u n ω) h
  have hmin : Tendsto (fun n ↦ P {ω | ¬ (rootNError m.estimate t n ω ∈ D n ∧
      IsMinOn (A n ω) (D n) (rootNError m.estimate t n ω))}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    apply measure_mono
    intro ω hw
    change ¬ (rootNError m.estimate t n ω ∈ D n ∧
      IsMinOn (A n ω) (D n) (rootNError m.estimate t n ω)) at hw
    intro hmax'
    apply hw
    have hs : a n (rootNError m.estimate t n ω) = m.estimate n ω := by
      have hne : Real.sqrt (n : ℝ) ≠ 0 := (Real.sqrt_pos.2 (Nat.cast_pos.mpr hn)).ne'
      change t + (Real.sqrt (n : ℝ))⁻¹ • (Real.sqrt (n : ℝ) • (m.estimate n ω - t)) = _
      rw [smul_smul, inv_mul_cancel₀ hne, one_smul, add_comm, sub_add_cancel]
    refine ⟨show a n (rootNError m.estimate t n ω) ∈ K by rw [hs]; exact hmax'.1, ?_⟩
    intro h hh
    exact sub_le_sub_left (by rw [hs]; exact hmax'.2 hh) _
  let t' : InteriorPoint Nuisance := ⟨interior K,isOpen_interior,t,htruth⟩
  have hcover (C : Set Nuisance) (hC : IsCompact C) : ∀ᶠ n : ℕ in atTop, C ⊆ D n := by
    obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp (isOpen_interior.mem_nhds htruth)
    obtain ⟨R,hR,hCR⟩ := hC.isBounded.subset_ball_lt 0 (0:Nuisance)
    have hroot := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    filter_upwards [hroot.eventually (eventually_gt_atTop (R/δ))] with n hn h hh
    have hnorm : ‖h‖ < R := by simpa only [Metric.mem_ball,dist_zero_right] using hCR hh
    have hr : 0 < Real.sqrt (n:ℝ) := (div_pos hR hδ).trans hn
    change a n h ∈ K
    apply interior_subset
    apply hball
    change t+(Real.sqrt (n:ℝ))⁻¹ • h ∈ Metric.ball t δ
    rw [Metric.mem_ball,dist_eq_norm,add_sub_cancel_left,norm_smul,
      Real.norm_of_nonneg (inv_nonneg.mpr hr.le),← div_eq_inv_mul]
    exact (div_lt_iff₀ hr).2 (hnorm.trans (by have h' := (div_lt_iff₀ hδ).mp hn; rwa [mul_comm] at h'))
  have herror := convex_argmin_in_probability
    (D := D) hcover hA H.convex_quadratic
    L hpoint hb H.curvature_pos hgrowth hmin
  have hmeas (n : ℕ) : AEMeasurable (rootNError m.estimate t n) P := by
    unfold rootNError
    exact ((m.measurable_estimate n).sub_const t).aemeasurable.const_smul (Real.sqrt (n:ℝ))
  have hdist := limit_of_sub_tendstoInMeasure hCLT hmeas herror
  exact ⟨herror, consistent_of_rootN_limit hdist, hdist⟩

theorem restricted_regular_mle_limit
    {X : Type*} [MeasurableSpace X] {ν : Measure X}
    {sample : IIDSample P ν} {parameter : InteriorPoint Nuisance}
    {logDensity : X → Nuisance → ℝ} {score : X → Nuisance} {J : Matrix (Fin 2) (Fin 2) ℝ}
    (H : RegularConcaveLikelihood sample parameter logDensity score J)
    (K : Set Nuisance) (hK : Convex ℝ K) (hsub : K ⊆ parameter.domain) (htruth : parameter.truth ∈ interior K)
    (m : EstimatorSequence Ω Nuisance)
    (hmax : MaximizesInProbability sample logDensity K m) :
    TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate parameter.truth n ω -
        (Matrix.toEuclideanCLM (𝕜 := ℝ) J⁻¹) (normalizedScore sample score n ω)) atTop (fun _ ↦ 0) ∧
      Consistent P m.estimate parameter.truth ∧ Efficient P m.estimate parameter.truth J := by
  have hpos (t : Nuisance) (ht : t ≠ 0) : 0 < ⟪(Matrix.toEuclideanCLM (𝕜 := ℝ) J) t, t⟫ := by
    rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
    simpa using H.posDef.dotProduct_mulVec_pos
      (show WithLp.ofLp t ≠ 0 from fun h ↦ ht (WithLp.ofLp_injective 2 h))
  have hnonneg (t : Nuisance) : 0 ≤ ⟪(Matrix.toEuclideanCLM (𝕜 := ℝ) J) t, t⟫ := by
    by_cases ht : t = 0
    · simp [ht]
    exact (hpos t ht).le
  have hsym (x y : Nuisance) : ⟪(Matrix.toEuclideanCLM (𝕜 := ℝ) J) x, y⟫ = ⟪(Matrix.toEuclideanCLM (𝕜 := ℝ) J) y, x⟫ :=
    (information_inner_comm H.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hmid (x : Nuisance) : (Matrix.toEuclideanCLM (𝕜 := ℝ) J) ((Matrix.toEuclideanCLM (𝕜 := ℝ) J⁻¹) x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit), map_one]
    rfl
  obtain ⟨k, hk, hbound⟩ := exists_quadratic_lower_bound ((Matrix.toEuclideanCLM (𝕜 := ℝ) J)) hpos
  let H' : ConcaveLikelihoodLocal sample parameter :=
    { logDensity := logDensity
      concave := H.concave
      score := score
      inverseHessian := (Matrix.toEuclideanCLM (𝕜 := ℝ) J⁻¹)
      quadratic := fun h ↦ ⟪(Matrix.toEuclideanCLM (𝕜 := ℝ) J) h, h⟫ / 2
      convex_quadratic := convex_quadratic ((Matrix.toEuclideanCLM (𝕜 := ℝ) J)) hsym hnonneg
      curvature := k / 2
      curvature_pos := by positivity
      growth := fun u h ↦ quadratic_growth ((Matrix.toEuclideanCLM (𝕜 := ℝ) J)) hsym hbound (hmid u) h
      pointwise := H.pointwise }
  have hCLT := H.toScoreMoments.inverse_information_clt sample
  obtain ⟨hlinear, hcons, hdist⟩ := restricted_concave_mle_limit H' K hK hsub htruth m hmax hCLT
  exact ⟨hlinear, hcons, H.posDef, hdist⟩

@[expose] def NuisanceOracle {a α : ℝ} (s : IIDSample P (distanceLaw a α))
    (b : EstimatorSequence Ω (ℝ × ℝ)) : Prop :=
  ∀ n > 1, ∀ᵐ ω ∂P, b.estimate n ω ∈ {p | 0 < p.1 ∧ 1 ≤ p.2} ∧
    IsMaxOn (fun p : ℝ × ℝ ↦ ∏ i : Fin n, distanceDensity p.1 p.2 (s.obs i ω))
      {p | 0 < p.1 ∧ 1 ≤ p.2} (b.estimate n ω)

noncomputable def latentSample {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) : IIDSample P (LocScale.law Gumbel.loss (latentTruth a α)) where
  obs i := (fun d ↦ -Real.log d) ∘ s.obs i
  independent := s.independent.comp (fun _ d ↦ -Real.log d) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun d : ℝ ↦ -Real.log d) (LocScale.law Gumbel.loss (latentTruth a α)) (distanceLaw a α) from
    ⟨(Real.measurable_log.neg).aemeasurable,by
      rw [← latent_map_eq ha h1,Measure.map_map (by fun_prop) (by fun_prop)]
      have he : (fun d : ℝ ↦ -Real.log d) ∘ (fun x : ℝ ↦ Real.exp (-x)) = id := by
        funext x; simp
      rw [he,Measure.map_id]⟩).comp (s.law i)

@[expose] noncomputable def sourceNuisance (p : ℝ × ℝ) : Nuisance :=
  !₂[p.2,-p.2*Real.log p.1]

@[expose] noncomputable def reportNuisance (q : Nuisance) : Nuisance :=
  !₂[Real.exp (-(q 1)/(q 0)),q 0]

theorem sourceNuisance_log {d a α : ℝ} (hd : 0 < d) (ha : 0 < a) (hα : 0 < α) :
    LocScale.sourceLogDensity Gumbel.loss (-Real.log d) (sourceNuisance (a,α)) =
      endpointLog d (0,a,α)+Real.log d := by
  unfold LocScale.sourceLogDensity Gumbel.loss sourceNuisance endpointLog
  simp only [Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one,zero_add]
  rw [Real.rpow_def_of_pos (div_pos hd ha),Real.log_div hd.ne' ha.ne']
  have he : -(α * -Real.log d - -α*Real.log a) = (Real.log d-Real.log a)*α := by ring
  rw [he]
  ring

theorem sourceNuisance_log_density {d a α : ℝ} (hd : 0 < d) (ha : 0 < a) (hα : 1 ≤ α) :
    LocScale.sourceLogDensity Gumbel.loss (-Real.log d) (sourceNuisance (a,α)) =
      Real.log (distanceDensity a α d)+Real.log d := by
  have hα' : 0 < α := by linarith
  rw [sourceNuisance_log hd ha hα']
  have hc : 0 < coefficient a α := Real.rpow_pos_of_pos (inv_pos.mpr ha) _
  have hp : 0 < d^(α-1) := Real.rpow_pos_of_pos hd _
  rw [distanceDensity,ite_eq_left hd,Real.log_mul (mul_ne_zero (mul_ne_zero hc.ne' hα'.ne') hp.ne')
    (Real.exp_ne_zero _),Real.log_exp,Real.log_mul (mul_ne_zero hc.ne' hα'.ne') hp.ne',
    Real.log_mul hc.ne' hα'.ne',Real.log_rpow hd]
  unfold coefficient endpointLog
  rw [Real.log_rpow (inv_pos.mpr ha),Real.log_inv,zero_add,div_eq_mul_inv,mul_comm d a⁻¹]
  ring

noncomputable def latentEstimator (v : EstimatorSequence Ω (ℝ × ℝ)) : EstimatorSequence Ω Nuisance :=
  ⟨fun n ω ↦ sourceNuisance (v.estimate n ω),fun n ↦ by
    unfold sourceNuisance
    have hm := v.measurable_estimate n
    fun_prop⟩

theorem latentEstimator_max {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (v : EstimatorSequence Ω (ℝ × ℝ))
    (hv : NuisanceOracle s v) :
    MaximizesInProbability (latentSample ha h1 s) (LocScale.sourceLogDensity Gumbel.loss)
      {q : Nuisance | 1 ≤ q 0} (latentEstimator v) := by
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have he : ∀ᵐ ω ∂P, (latentEstimator v).estimate n ω ∈ {q : Nuisance | 1 ≤ q 0} ∧
      IsMaxOn (sampleLogLikelihood (latentSample ha h1 s) (LocScale.sourceLogDensity Gumbel.loss) n ω)
        {q : Nuisance | 1 ≤ q 0} ((latentEstimator v).estimate n ω) := by
    filter_upwards [hv n hn,hsupport] with ω hw hd
    let p := v.estimate n ω
    have hp : 0 < p.1 ∧ 1 ≤ p.2 := hw.1
    refine ⟨hp.2,?_⟩
    intro q hq
    let q' := (Real.exp (-(q 1)/(q 0)),q 0)
    have hq' : 0 < q'.1 ∧ 1 ≤ q'.2 := ⟨Real.exp_pos _,hq⟩
    have hqeq : sourceNuisance q'=q := by
      ext i
      fin_cases i
      · rfl
      · change -q 0*Real.log (Real.exp (-(q 1)/(q 0)))=q 1
        rw [Real.log_exp]
        field_simp [show q 0 ≠ 0 by linarith [hq]]
    have hpos (r : ℝ × ℝ) (hr : 0 < r.1 ∧ 1 ≤ r.2) (i : Fin n) :
        0 < distanceDensity r.1 r.2 (s.obs i ω) := by
      rw [distanceDensity,ite_eq_left (hd i)]
      unfold coefficient
      exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr hr.1) _) (by linarith [hr.2]))
        (Real.rpow_pos_of_pos (hd i) _)) (Real.exp_pos _)
    have hle := hw.2 hq'
    have hprod := Real.strictMonoOn_log.monotoneOn
      (Finset.prod_pos fun i _ ↦ hpos q' hq' i) (Finset.prod_pos fun i _ ↦ hpos p hp i) hle
    rw [Real.log_prod (fun i _ ↦ (hpos q' hq' i).ne'),Real.log_prod (fun i _ ↦ (hpos p hp i).ne')] at hprod
    change sampleLogLikelihood (latentSample ha h1 s) (LocScale.sourceLogDensity Gumbel.loss) n ω q ≤
      sampleLogLikelihood (latentSample ha h1 s) (LocScale.sourceLogDensity Gumbel.loss) n ω (sourceNuisance p)
    rw [← hqeq]
    unfold sampleLogLikelihood
    simp only [latentSample,Function.comp_apply]
    simp_rw [sourceNuisance_log_density (hd _) hq'.1 hq'.2,sourceNuisance_log_density (hd _) hp.1 hp.2,
      Finset.sum_add_distrib,← Fin.sum_univ_eq_sum_range]
    linarith
  exact (ae_iff.mp he).symm

theorem latent_oracle_linearization {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (v : EstimatorSequence Ω (ℝ × ℝ))
    (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun n ω ↦
      rootNError (latentEstimator v).estimate (LocScale.toSource (latentTruth a α)) n ω -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α))⁻¹
        (normalizedScore (latentSample ha h1 s)
          (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α))) n ω))
      atTop (fun _ ↦ 0) ∧
    Consistent P (latentEstimator v).estimate (LocScale.toSource (latentTruth a α)) ∧
    Efficient P (latentEstimator v).estimate (LocScale.toSource (latentTruth a α))
      (LocScale.sourceInformation Gumbel.loss (latentTruth a α)) := by
  let p := latentTruth a α
  have hp : p ∈ LocScale.domain := latentTruth_mem ha h1
  let := Gumbel.isProbabilityMeasure_law hp
  have h := LocScale.scoreMoments_and_curvature Gumbel.contDiff_loss hp Gumbel.integrable_score_weight
    (fun z ↦ by rw [Gumbel.second_deriv]; positivity) (by rw [Gumbel.second_deriv]; positivity)
  have H := LocScale.regular_of_local_second_deriv hp Gumbel.contDiff_loss Gumbel.convex_loss
    (latentSample ha h1 s) h.1 (δ := Gumbel.radius p) (fun v ↦ by unfold Gumbel.radius; positivity)
      (Gumbel.envelope_memLp hp) (Gumbel.segment_bound hp) h.2
  let K : Set Nuisance := {q | 1 ≤ q 0}
  have hc : Convex ℝ K := by
    intro x hx y hy r t hr ht hrt
    change 1 ≤ r*x 0+t*y 0
    have hx' : 1 ≤ x 0 := hx
    have hy' : 1 ≤ y 0 := hy
    nlinarith [mul_le_mul_of_nonneg_left hx' hr,mul_le_mul_of_nonneg_left hy' ht]
  have hsub : K ⊆ (LocScale.sourcePoint (LocScale.toSource p) (LocScale.toSource_mapsTo hp)).domain :=
    fun q hq ↦ show 0 < q 0 from lt_of_lt_of_le zero_lt_one hq
  have htruth : LocScale.toSource p ∈ interior K := by
    apply mem_interior_iff_mem_nhds.mpr
    apply mem_of_superset ((isOpen_lt continuous_const (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0)).mem_nhds
      (show 1 < (LocScale.toSource p) 0 by
        rw [show p=latentTruth a α from rfl,latentTruth_eq ha h1]
        change 1 < α⁻¹⁻¹
        rwa [inv_inv]))
    exact fun q hq ↦ le_of_lt hq
  exact restricted_regular_mle_limit H K hc hsub htruth (latentEstimator v) (latentEstimator_max ha h1 s v hv)

@[expose] noncomputable def scoreMap (a α : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![0,-α/a;1,-Real.log a]

@[expose] noncomputable def reportJacobian (a α : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-a*Real.log a/α,-a/α;1,0]

theorem scoreMap_transpose_inverse {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    reportJacobian a α * (scoreMap a α)ᵀ = 1 := by
  unfold reportJacobian scoreMap
  rw [Matrix.one_fin_two]
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp only [Matrix.mul_apply,Fin.sum_univ_two,Matrix.transpose_apply,Matrix.of_apply,Matrix.cons_val',Matrix.cons_val_zero,
      Matrix.cons_val_one,Fin.isValue,Fin.zero_eta,Fin.mk_one,zero_mul,mul_zero,zero_add,add_zero,mul_one,one_mul] <;>
    (try (field_simp [ha.ne',show α ≠ 0 by linarith] <;> ring))

theorem scoreMap_inverse {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    scoreMap a α * (reportJacobian a α)ᵀ = 1 := by
  unfold scoreMap reportJacobian
  rw [Matrix.one_fin_two]
  ext i j
  fin_cases i <;> fin_cases j <;>
    simp only [Matrix.mul_apply,Fin.sum_univ_two,Matrix.transpose_apply,Matrix.of_apply,Matrix.cons_val',Matrix.cons_val_zero,
      Matrix.cons_val_one,Fin.isValue,Fin.zero_eta,Fin.mk_one,zero_mul,mul_zero,zero_add,add_zero,mul_one,one_mul] <;>
    (try (field_simp [ha.ne',show α ≠ 0 by linarith] <;> ring))

theorem nuisance_score_map {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (x : ℝ) :
    nuisanceScore a α (Real.exp (-x)) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) (scoreMap a α)
        (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)) x) := by
  ext i
  have he := nuisance_projection ha h1 x (EuclideanSpace.single i 1)
  rw [EuclideanSpace.inner_single_right] at he
  simp only [one_mul,starRingEnd_apply,star_trivial] at he
  rw [he,show (Matrix.toEuclideanCLM (𝕜 := ℝ) (scoreMap a α)
      (LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α)) x)) i = _ from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  fin_cases i <;>
    simp [scoreMap,Matrix.mulVec,dotProduct,Fin.sum_univ_two,PiLp.inner_apply,RCLike.inner_apply] <;> ring

theorem reportJacobian_deriv {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    HasFDerivAt reportNuisance (Matrix.toEuclideanCLM (𝕜 := ℝ) (reportJacobian a α))
      (LocScale.toSource (latentTruth a α)) := by
  let q := LocScale.toSource (latentTruth a α)
  have hq0 : q 0 = α := by unfold q; rw [latentTruth_eq ha h1]; exact inv_inv _
  have hq1 : q 1 = -Real.log a*α := by unfold q; rw [latentTruth_eq ha h1]; change -Real.log a/α⁻¹ = _; rw [div_inv_eq_mul]
  have hα : 0 < α := by linarith
  have hq : q 0 ≠ 0 := hq0.trans_ne hα.ne'
  let L := Matrix.toEuclideanCLM (𝕜 := ℝ) (reportJacobian a α)
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    let r0 := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 0
    let r1 := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1
    have hi := (hasDerivAt_inv hq).comp_hasFDerivAt q (r0.hasFDerivAt (x := q))
    have hh := (r1.hasFDerivAt (x := q)).neg.mul hi
    have h := (Real.hasDerivAt_exp (-(q 1)*(q 0)⁻¹)).comp_hasFDerivAt q hh
    convert h using 1
    · funext z
      simp [reportNuisance,div_eq_mul_inv,r0,r1]
    · ext z
      rw [ContinuousLinearMap.comp_apply]
      change (L z) 0 = _
      rw [show (L z) 0 = _ from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [reportJacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_two,hq0,hq1,Real.exp_log ha]
      rw [show Real.log a*α*α⁻¹ = Real.log a by field_simp <;> ring,Real.exp_log ha]
      change _ = a*(q 1*((α^2)⁻¹*z 0)) - a*((q 0)⁻¹*z 1)
      rw [hq0,hq1]
      field_simp
      ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 0).hasFDerivAt (x := q)
    convert h using 1
    · rfl
    · ext z
      rw [ContinuousLinearMap.comp_apply]
      change (L z) 1 = z 0
      rw [show (L z) 1 = _ from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [reportJacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_two]

theorem nuisance_information_map {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    information a α = scoreMap a α * LocScale.sourceInformation Gumbel.loss (latentTruth a α) *
      (scoreMap a α)ᵀ := by
  let Y := LocScale.sourceScore Gumbel.loss (LocScale.toSource (latentTruth a α))
  let ν := LocScale.law Gumbel.loss (latentTruth a α)
  let B := scoreMap a α
  have hs := latent_score_moments ha h1
  have hm := nuisance_score_moments ha h1
  have hcoord (i : Fin 2) : MemLp (fun x ↦ Y x i) 2 ν := by
    convert hs.square_integrable (EuclideanSpace.single i 1) using 1
    funext x
    simp [EuclideanSpace.inner_single_right] <;> rfl
  have hi (i j : Fin 2) : Integrable (fun x ↦ Y x i*Y x j) ν :=
    memLp_one_iff_integrable.mp ((hcoord i).fun_mul (hcoord j))
  ext i j
  unfold information
  rw [← latent_map_eq ha h1,integral_map (by fun_prop)]
  · simp_rw [nuisance_score_map ha h1]
    have hop (x : ℝ) (i : Fin 2) :
        (Matrix.toEuclideanCLM (𝕜 := ℝ) B (Y x)) i = ∑ k,B i k*Y x k :=
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) i
    change (∫ x,(Matrix.toEuclideanCLM (𝕜 := ℝ) B (Y x)) i *
      (Matrix.toEuclideanCLM (𝕜 := ℝ) B (Y x)) j ∂ν) =
      (B*LocScale.sourceInformation Gumbel.loss (latentTruth a α)*Bᵀ) i j
    simp_rw [hop,Matrix.mul_apply,Matrix.transpose_apply,LocScale.sourceInformation]
    change (∫ x,(∑ k,B i k*Y x k)*(∑ l,B j l*Y x l) ∂ν) =
      ∑ l,(∑ k,B i k*(∫ x,Y x k*Y x l ∂ν))*B j l
    simp_rw [← integral_const_mul,← integral_finsetSum _ (fun k _ ↦ (hi k _).const_mul _),
      ← integral_mul_const,← integral_finsetSum _ (fun l _ ↦
        (integrable_finsetSum _ (fun k _ ↦ (hi k l).const_mul _)).mul_const _)]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by simp [Fin.sum_univ_two]; ring
  · exact (((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).measurable.comp hm.measurable_score).mul
      ((PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) j).measurable.comp hm.measurable_score)).aestronglyMeasurable

theorem nuisance_inverse_map {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    reportJacobian a α * (LocScale.sourceInformation Gumbel.loss (latentTruth a α))⁻¹ =
      (information a α)⁻¹ * scoreMap a α := by
  let B := scoreMap a α
  let D := reportJacobian a α
  let I := information a α
  let J := LocScale.sourceInformation Gumbel.loss (latentTruth a α)
  have hI : IsUnit I := (nuisance_score_moments ha h1).posDef.isUnit
  have hJ : IsUnit J := (latent_score_moments ha h1).posDef.isUnit
  have hD : Bᵀ*D=1 := by
    exact mul_eq_one_comm.mp (scoreMap_transpose_inverse ha h1)
  have hm : I*(D*J⁻¹)=B := by
    rw [show I=B*J*Bᵀ from nuisance_information_map ha h1]
    rw [mul_assoc (B*J) Bᵀ (D*J⁻¹),← mul_assoc Bᵀ D J⁻¹,hD,one_mul,mul_assoc,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp hJ),mul_one]
  have hh := congrArg (fun M : Matrix (Fin 2) (Fin 2) ℝ ↦ I⁻¹*M) hm
  rw [← mul_assoc,Matrix.nonsing_inv_mul I ((Matrix.isUnit_iff_isUnit_det _).mp hI),one_mul] at hh
  exact hh

theorem nuisance_error_add {A B : ℕ → Ω → Nuisance}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ 0)) (hB : TendstoInMeasure P B atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ A n ω+B n ω) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hA hB ⊢
  intro ε hε
  have hh := (hA (ε/2) (by linarith)).add (hB (ε/2) (by linarith))
  rw [zero_add] at hh
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hh
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t := _ ∪ _) ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra! hn
  simp only [mem_union,mem_ofPred_eq,not_or,not_le,sub_zero] at hn
  simp only [mem_ofPred_eq,sub_zero] at hw
  linarith [norm_add_le (A n ω) (B n ω)]

theorem nuisance_error_clm {A : ℕ → Ω → Nuisance}
    (hA : TendstoInMeasure P A atTop (fun _ ↦ 0)) (L : Nuisance →L[ℝ] Nuisance) :
    TendstoInMeasure P (fun n ω ↦ L (A n ω)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm] at hA ⊢
  intro ε hε
  have hpos : 0 < ‖L‖+1 := by positivity
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (hA (ε/(‖L‖+1)) (div_pos hε hpos)) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hw
  simp only [mem_ofPred_eq,sub_zero] at hw ⊢
  apply (div_le_iff₀ hpos).mpr
  have hh := L.le_opNorm (A n ω)
  nlinarith [norm_nonneg (A n ω)]

theorem nuisance_oracle_linearization {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) (v : EstimatorSequence Ω (ℝ × ℝ))
    (hv : NuisanceOracle s v) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt (n:ℝ) •
      (nuisance (0,v.estimate n ω)-nuisance (0,a,α)) -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
        (normalizedScore s (nuisanceScore a α) n ω)) atTop (fun _ ↦ 0) := by
  let q := LocScale.toSource (latentTruth a α)
  let m := latentEstimator v
  let L := Matrix.toEuclideanCLM (𝕜 := ℝ) (reportJacobian a α)
  let J := Matrix.toEuclideanCLM (𝕜 := ℝ) (LocScale.sourceInformation Gumbel.loss (latentTruth a α))⁻¹
  let Y := normalizedScore (latentSample ha h1 s) (LocScale.sourceScore Gumbel.loss q)
  let I := Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
  have h := latent_oracle_linearization ha h1 s v hv
  have hd := Reparam.delta_remainder (m := m) (reportJacobian_deriv ha h1) h.2.2.2
  have hl := nuisance_error_clm h.1 L
  have hh := nuisance_error_add hd hl
  have hq : q = sourceNuisance (a,α) := by
    unfold q
    rw [latentTruth_eq ha h1]
    ext i; fin_cases i
    · exact inv_inv _
    · change -Real.log a/α⁻¹ = -α*Real.log a
      rw [div_inv_eq_mul]
      ring
  have hreport {p : ℝ × ℝ} (hp : 0 < p.1 ∧ 1 ≤ p.2) :
      reportNuisance (sourceNuisance p) = nuisance (0,p) := by
    ext i; fin_cases i
    · change Real.exp (-(-p.2*Real.log p.1)/p.2)=p.1
      rw [show -(-p.2*Real.log p.1)/p.2 = Real.log p.1 by field_simp [show p.2 ≠ 0 by linarith [hp.2]] <;> ring,
        Real.exp_log hp.1]
    · rfl
  have ht : reportNuisance q = nuisance (0,a,α) := by rw [hq]; exact hreport ⟨ha,h1.le⟩
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  apply hh.congr' ?_ (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  filter_upwards [hv n hn,hsupport] with ω hw hpos
  have he : normalizedScore s (nuisanceScore a α) n ω =
      Matrix.toEuclideanCLM (𝕜 := ℝ) (scoreMap a α) (Y n ω) := by
    unfold Y normalizedScore
    rw [map_smul,map_sum]
    congr 1
    apply Finset.sum_congr rfl
    intro i _
    change nuisanceScore a α (s.obs i ω) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) (scoreMap a α)
        (LocScale.sourceScore Gumbel.loss q (-Real.log (s.obs i ω)))
    have h := nuisance_score_map ha h1 (-Real.log (s.obs i ω))
    rwa [neg_neg,Real.exp_log (hpos i)] at h
  have hmap : L (J (Y n ω)) = I (normalizedScore s (nuisanceScore a α) n ω) := by
    rw [he]
    unfold L J I
    rw [← mul_apply_eq_comp,← mul_apply_eq_comp,← map_mul,← map_mul,nuisance_inverse_map ha h1]
  change rootNError (fun k w ↦ reportNuisance (m.estimate k w)) (reportNuisance q) n ω -
      L (rootNError m.estimate q n ω) +
      L (rootNError m.estimate q n ω-J (Y n ω)) = _
  rw [map_sub,sub_add_sub_cancel,ht,rootNError]
  have hrep : reportNuisance (m.estimate n ω) = nuisance (0,v.estimate n ω) := hreport hw.1
  rw [hrep,hmap]

@[expose] noncomputable def mixedError {a α : ℝ} (m : EstimatorSequence Ω Param)
    (n : ℕ) (ω : Ω) : ℝ × Nuisance :=
  (Edge.scale (coefficient a α) α n*(chart (m.estimate n ω)).1,
    Real.sqrt (n:ℝ) • (nuisance (chart (m.estimate n ω))-nuisance (0,a,α)))

@[expose] noncomputable def oracleError {a α : ℝ} (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) : ℝ × Nuisance :=
  (Edge.scale (coefficient a α) α n*b.estimate n ω,
    Real.sqrt (n:ℝ) • (nuisance (0,v.estimate n ω)-nuisance (0,a,α)))

@[expose] noncomputable def sourceExpSum {n : ℕ} (x : Fin n → ℝ) (β : ℝ) : ℝ :=
  ∑ i,Real.exp (-β*x i)

@[expose] noncomputable def sourceProfile {n : ℕ} (x : Fin n → ℝ) (β : ℝ) : ℝ :=
  (n:ℝ)*Real.log β-β*(∑ i,x i)+(n:ℝ)*Real.log ((n:ℝ)/sourceExpSum x β)-n

theorem sourceExpSum_pos {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (β : ℝ) :
    0 < sourceExpSum x β := by
  unfold sourceExpSum
  exact Finset.sum_pos (fun _ _ ↦ Real.exp_pos _) ⟨⟨0,hn⟩,Finset.mem_univ _⟩

theorem source_likelihood_formula {n : ℕ} (x : Fin n → ℝ) (q : Nuisance) :
    finLogLikelihood (LocScale.sourceLogDensity Gumbel.loss) x q =
      (n:ℝ)*Real.log (q 0)-q 0*(∑ i,x i)+(n:ℝ)*q 1-
        Real.exp (q 1)*sourceExpSum x (q 0) := by
  unfold finLogLikelihood LocScale.sourceLogDensity Gumbel.loss sourceExpSum
  simp_rw [show ∀ i : Fin n, -(q 0*x i-q 1)=q 1+(-q 0*x i) by intro i; ring,Real.exp_add]
  simp only [Finset.sum_sub_distrib,Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul,← Finset.mul_sum]
  ring

theorem source_profile_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (q : Nuisance) :
    finLogLikelihood (LocScale.sourceLogDensity Gumbel.loss) x q ≤ sourceProfile x (q 0) := by
  rw [source_likelihood_formula]
  unfold sourceProfile
  let T := sourceExpSum x (q 0)
  have hT : 0 < T := sourceExpSum_pos hn x _
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hE := Real.log_le_sub_one_of_pos (div_pos (mul_pos (Real.exp_pos (q 1)) hT) hn')
  rw [Real.log_div (mul_ne_zero (Real.exp_ne_zero _) hT.ne') hn'.ne',
    Real.log_mul (Real.exp_ne_zero _) hT.ne',Real.log_exp] at hE
  rw [Real.log_div hn'.ne' hT.ne']
  have hh := (le_div_iff₀ hn').mp (show q 1+Real.log T-Real.log n+1 ≤ Real.exp (q 1)*T/n by linarith)
  nlinarith

theorem source_profile_attains {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (β : ℝ) :
    finLogLikelihood (LocScale.sourceLogDensity Gumbel.loss) x
      (!₂[β,Real.log ((n:ℝ)/sourceExpSum x β)] : Nuisance) = sourceProfile x β := by
  rw [source_likelihood_formula]
  unfold sourceProfile
  simp only [Fin.isValue,Matrix.cons_val_zero,Matrix.cons_val_one]
  rw [Real.exp_log (div_pos (Nat.cast_pos.mpr hn) (sourceExpSum_pos hn x β))]
  field_simp [(sourceExpSum_pos hn x β).ne']

theorem source_profile_max_exists {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∃ i j, x i ≠ x j) :
    ∃ β, 1 ≤ β ∧ IsMaxOn (sourceProfile x) (Ici 1) β := by
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ x
    (show (Finset.univ : Finset (Fin n)).Nonempty from ⟨⟨0,hn⟩,Finset.mem_univ _⟩)
  have hmin (i : Fin n) : x j ≤ x i := hj i (Finset.mem_univ _)
  have hgap : 0 < (∑ i,x i)-(n:ℝ)*x j := by
    have hne : ∃ i, x j < x i := by
      by_contra! h
      obtain ⟨i,k,hik⟩ := hx
      exact hik ((le_antisymm (h i) (hmin i)).trans (le_antisymm (h k) (hmin k)).symm)
    obtain ⟨i,hi⟩ := hne
    have hh : (∑ _i : Fin n,x j) < ∑ i,x i :=
      Finset.sum_lt_sum (fun k _ ↦ hmin k) ⟨i,Finset.mem_univ _,hi⟩
    simpa using sub_pos.mpr hh
  have hbound (β : ℝ) :
      sourceProfile x β ≤ (n:ℝ)*Real.log β-β*((∑ i,x i)-(n:ℝ)*x j)+(n:ℝ)*Real.log n-n := by
    have he : Real.exp (-β*x j) ≤ sourceExpSum x β :=
      Finset.single_le_sum (f := fun i ↦ Real.exp (-β*x i)) (fun i _ ↦ (Real.exp_pos _).le) (Finset.mem_univ j)
    have hlog := Real.log_le_log (Real.exp_pos _) he
    rw [Real.log_exp] at hlog
    unfold sourceProfile
    rw [Real.log_div (Nat.cast_ne_zero.mpr hn.ne') (sourceExpSum_pos hn x β).ne']
    nlinarith [mul_le_mul_of_nonneg_left hlog (Nat.cast_nonneg n : (0:ℝ) ≤ n)]
  let A := (∑ i,x i)-(n:ℝ)*x j
  have hA : 0 < A := hgap
  have ht : Tendsto (fun β : ℝ ↦ Real.log β/β) atTop (𝓝 0) := by
    simpa using (isLittleO_log_rpow_atTop (show 0 < (1:ℝ) by norm_num)).tendsto_div_nhds_zero
  have hlim : Tendsto (fun β : ℝ ↦ (n:ℝ)*Real.log β-β*A+(n:ℝ)*Real.log n-n) atTop atBot := by
    have ht' := (ht.const_mul (n:ℝ)).sub_const A
    rw [mul_zero,zero_sub] at ht'
    have hprod := Tendsto.atTop_mul_neg (show -A < 0 by linarith) tendsto_id ht'
    have h := tendsto_atBot_add_const_right _ ((n:ℝ)*Real.log n-n) hprod
    refine h.congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℝ)] with β hβ
    simp only [id_eq]
    field_simp [hβ.ne']
    ring
  obtain ⟨M,hM⟩ := eventually_atTop.mp (hlim.eventually (eventually_lt_atBot (sourceProfile x 1)))
  let B := max 1 M
  have hcont : ContinuousOn (sourceProfile x) (Icc 1 B) := by
    unfold sourceProfile
    apply ContinuousOn.sub _ continuousOn_const
    apply ContinuousOn.add
    · apply ContinuousOn.sub
      · exact (Real.continuousOn_log.mono (fun β (hβ : β ∈ Icc 1 B) ↦ ne_of_gt (zero_lt_one.trans_le hβ.1))).const_mul _
      · fun_prop
    · apply ContinuousOn.const_mul
      apply ContinuousOn.log
      · apply ContinuousOn.div continuousOn_const
        · unfold sourceExpSum; fun_prop
        · exact fun β _ ↦ (sourceExpSum_pos hn x β).ne'
      · exact fun β _ ↦ div_ne_zero (Nat.cast_ne_zero.mpr hn.ne') (sourceExpSum_pos hn x β).ne'
  have hmem : (1:ℝ) ∈ Icc 1 B := ⟨le_rfl,le_max_left _ _⟩
  obtain ⟨β,hβ,hm⟩ := isCompact_Icc.exists_isMaxOn ⟨1,hmem⟩ hcont
  refine ⟨β,hβ.1,?_⟩
  intro y hy
  by_cases hyB : y ≤ B
  · exact hm ⟨hy,hyB⟩
  · exact (hbound y).trans ((hM y ((le_max_right _ _).trans (le_of_not_ge hyB))).le.trans (hm hmem))

theorem sourceProfile_continuous {n : ℕ} (hn : 0 < n)
    {D : Type*} [TopologicalSpace D] {x : D → Fin n → ℝ} {β : D → ℝ}
    (hx : Continuous x) (hβ : Continuous β) (hpos : ∀ z, 0 < β z) :
    Continuous (fun z ↦ sourceProfile (x z) (β z)) := by
  have hsum : Continuous (fun z ↦ sourceExpSum (x z) (β z)) := by
    unfold sourceExpSum
    apply continuous_finsetSum
    intro i _
    exact Real.continuous_exp.comp (hβ.neg.mul ((continuous_apply i).comp hx))
  have hlog := hβ.log (fun z ↦ (hpos z).ne')
  have hlogS := (continuous_const.div hsum (fun z ↦ (sourceExpSum_pos hn (x z) (β z)).ne')).log
    (fun z ↦ div_ne_zero (Nat.cast_ne_zero.mpr hn.ne') (sourceExpSum_pos hn (x z) (β z)).ne')
  have hsumX : Continuous (fun z ↦ ∑ i,x z i) := continuous_finsetSum _ fun i _ ↦ (continuous_apply i).comp hx
  exact (((hlog.const_mul (n:ℝ)).sub (hβ.mul hsumX)).add (hlogS.const_mul (n:ℝ))).sub continuous_const

theorem source_profile_measurable_selector {n : ℕ} (hn : 0 < n) :
    ∃ f : (Fin n → ℝ) → ℝ, Measurable f ∧ ∀ x, 1 ≤ f x ∧
      ((∃ i j,x i≠x j) → IsMaxOn (sourceProfile x) (Ici 1) (f x)) := by
  classical
  let D := Fin n → ℝ
  let N : Set D := {x | ∃ i j,x i≠x j}
  have hN : MeasurableSet N := by
    rw [show N=⋃ i : Fin n,⋃ j : Fin n,{x : D | x i≠x j} by ext x; simp [N]]
    exact MeasurableSet.iUnion fun i ↦ MeasurableSet.iUnion fun j ↦
      (measurableSet_eq_fun (measurable_pi_apply i) (measurable_pi_apply j)).compl
  let G (x : D) := {β | 1 ≤ β ∧ IsMaxOn (sourceProfile x) (Ici 1) β}
  have hG (x : D) : IsClosed (G x) := by
    have hc : ContinuousOn (sourceProfile x) (Ici 1) := by
      rw [continuousOn_iff_continuous_restrict]
      exact sourceProfile_continuous hn continuous_const continuous_subtype_val
        (fun z : Ici (1:ℝ) ↦ zero_lt_one.trans_le z.prop)
    let S : Set (Ici (1:ℝ)) := ⋂ β : Ici (1:ℝ), {γ | sourceProfile x β ≤ sourceProfile x γ}
    have hS : IsClosed S := by
      apply isClosed_iInter
      intro β
      exact isClosed_le continuous_const (sourceProfile_continuous hn continuous_const continuous_subtype_val
        (fun γ : Ici (1:ℝ) ↦ zero_lt_one.trans_le γ.prop))
    have he : G x = Subtype.val '' S := by
      ext γ
      constructor
      · intro h
        refine ⟨⟨γ,h.1⟩,?_,rfl⟩
        exact mem_iInter.mpr fun β ↦ h.2 β.prop
      · rintro ⟨γ,hγ,rfl⟩
        refine ⟨γ.prop,?_⟩
        intro β hβ
        exact (mem_iInter.mp hγ) ⟨β,hβ⟩
    rw [he]
    exact isClosed_Ici.isClosedMap_subtype_val _ hS
  let f (x : D) := if x ∈ N then sInf (G x) else 1
  have hfG (x : D) (hx : x ∈ N) : f x ∈ G x := by
    unfold f
    rw [ite_eq_left hx]
    have hne : (G x).Nonempty := by
      obtain ⟨β,hβ,hm⟩ := source_profile_max_exists hn x hx
      exact ⟨β,hβ,hm⟩
    exact (hG x).csInf_mem hne ⟨1,fun _ h ↦ h.1⟩
  have hfmin (x : D) (hx : x ∈ N) (β : ℝ) (hβ : β ∈ G x) : f x ≤ β := by
    unfold f
    rw [ite_eq_left hx]
    exact csInf_le ⟨1,fun _ h ↦ h.1⟩ hβ
  refine ⟨f,measurable_of_Iic fun t ↦ ?_,fun x ↦ ?_⟩
  · let K := Icc (1:ℝ) t
    let : CompactSpace K := isCompact_iff_compactSpace.mp isCompact_Icc
    let S : Set (D × K) := {z | IsMaxOn (sourceProfile z.1) (Ici 1) z.2}
    have hS : IsClosed S := by
      rw [show S = ⋂ β : Ici (1:ℝ),{z : D × K | sourceProfile z.1 β ≤ sourceProfile z.1 z.2} by
        ext z; simp only [S,mem_iInter,mem_ofPred_eq,isMaxOn_iff]
        exact ⟨fun h β ↦ h β β.prop,fun h β hβ ↦ h ⟨β,hβ⟩⟩]
      apply isClosed_iInter
      intro β
      exact isClosed_le (sourceProfile_continuous hn continuous_fst continuous_const
        (fun _ ↦ zero_lt_one.trans_le β.prop))
        (sourceProfile_continuous hn continuous_fst (continuous_subtype_val.comp continuous_snd)
          (fun z ↦ zero_lt_one.trans_le z.2.prop.1))
    have hme : f ⁻¹' Iic t = (N ∩ Prod.fst '' S) ∪ (if 1 ≤ t then Nᶜ else ∅) := by
      ext x
      by_cases hx : x ∈ N
      · have hh := hfG x hx
        simp only [mem_preimage,mem_Iic,mem_union,mem_inter_iff,hx,true_and]
        have hoff : x ∉ (if 1 ≤ t then Nᶜ else ∅) := by split <;> simp [hx]
        rw [or_iff_left hoff]
        constructor
        · intro h
          exact ⟨(x,⟨f x,hh.1,h⟩),hh.2,rfl⟩
        · rintro ⟨⟨y,u⟩,hu,rfl⟩
          exact (hfmin y hx u ⟨u.prop.1,hu⟩).trans u.prop.2
      · by_cases ht : 1 ≤ t <;> simp [f,hx,ht]
    rw [hme]
    exact (hN.inter (isClosedMap_fst_of_compactSpace _ hS).measurableSet).union
      (by split; exact hN.compl; exact MeasurableSet.empty)
  · by_cases hx : x ∈ N
    · exact ⟨(hfG x hx).1,fun _ ↦ (hfG x hx).2⟩
    · refine ⟨?_,fun h ↦ (hx h).elim⟩
      simp [f,hx]

theorem nuisanceOracle_exists {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ v, NuisanceOracle s v := by
  classical
  let z := latentSample ha h1 s
  let ν := LocScale.law Gumbel.loss (latentTruth a α)
  haveI : NullSingletonClass ν := by unfold ν LocScale.law; infer_instance
  let obs (i : ℕ) := (z.law i).aemeasurable.mk (z.obs i)
  have hobs (i : ℕ) : Measurable (obs i) := (z.law i).aemeasurable.measurable_mk
  have hchoice (n : ℕ) : ∃ f : (Fin n → ℝ) → ℝ, Measurable f ∧ ∀ x, 1 ≤ f x ∧
      (0 < n → (∃ i j,x i≠x j) → IsMaxOn (sourceProfile x) (Ici 1) (f x)) := by
    by_cases hn : 0 < n
    · obtain ⟨f,hm,hf⟩ := source_profile_measurable_selector hn
      exact ⟨f,hm,fun x ↦ ⟨(hf x).1,fun _ ↦ (hf x).2⟩⟩
    · exact ⟨fun _ ↦ 1,measurable_const,fun _ ↦ ⟨le_rfl,fun h ↦ (hn h).elim⟩⟩
  choose f hfm hf using hchoice
  let β (n : ℕ) (ω : Ω) := f n (fun i : Fin n ↦ obs i ω)
  let t (n : ℕ) (ω : Ω) := Real.log ((n:ℝ)/sourceExpSum (fun i : Fin n ↦ obs i ω) (β n ω))
  let v : EstimatorSequence Ω (ℝ × ℝ) :=
    ⟨fun n ω ↦ (Real.exp (-(t n ω)/(β n ω)),β n ω),fun n ↦ by
      have hb : Measurable (β n) := (hfm n).comp (Measurable.of_eval fun i : Fin n ↦ hobs i)
      unfold t sourceExpSum
      fun_prop⟩
  refine ⟨v,?_⟩
  intro n hn
  have hn0 : 0 < n := by omega
  have hsup : ∀ᵐ ω ∂P, ∀ i, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    have h := (edgeLaw ha (show 0 < α by linarith)).distance_pos
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have he : ∀ᵐ ω ∂P, ∀ i, z.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (z.law i).aemeasurable.ae_eq_mk
  filter_upwards [hsup,he,Threshold.ae_nonconstant z (show 2 ≤ n by omega)] with ω hd he hnc
  let x (i : Fin n) := obs i ω
  have hnc' : ∃ i j,x i≠x j := by
    obtain ⟨i,j,hij⟩ := hnc
    exact ⟨i,j,by simpa [x,← he] using hij⟩
  have hβ : 1 ≤ β n ω := (hf n x).1
  have hmax := (hf n x).2 hn0 hnc'
  let p := v.estimate n ω
  have hp : 0 < p.1 ∧ 1 ≤ p.2 := ⟨Real.exp_pos _,hβ⟩
  refine ⟨hp,?_⟩
  intro q hq
  have hq' : 0 < q.1 ∧ 1 ≤ q.2 := hq
  have hsource : sourceNuisance p = (!₂[β n ω,t n ω] : Nuisance) := by
    ext i; fin_cases i
    · rfl
    · change -β n ω * Real.log (Real.exp (-(t n ω)/(β n ω))) = t n ω
      rw [Real.log_exp]
      field_simp [show β n ω ≠ 0 by linarith]
  have hm : finLogLikelihood (LocScale.sourceLogDensity Gumbel.loss) x (sourceNuisance q) ≤
      finLogLikelihood (LocScale.sourceLogDensity Gumbel.loss) x (sourceNuisance p) := by
    rw [hsource,show t n ω=Real.log ((n:ℝ)/sourceExpSum x (β n ω)) from rfl,source_profile_attains hn0]
    exact (source_profile_bound hn0 x (sourceNuisance q)).trans (hmax hq'.2)
  have hlog (r : ℝ × ℝ) (hr : 0 < r.1 ∧ 1 ≤ r.2) :
      finLogLikelihood (LocScale.sourceLogDensity Gumbel.loss) x (sourceNuisance r) =
        (∑ i : Fin n, Real.log (distanceDensity r.1 r.2 (s.obs i ω)))+∑ i : Fin n,Real.log (s.obs i ω) := by
    unfold finLogLikelihood x
    simp_rw [← he]
    change (∑ i : Fin n,LocScale.sourceLogDensity Gumbel.loss (-Real.log (s.obs i ω)) (sourceNuisance r)) = _
    simp_rw [sourceNuisance_log_density (hd _) hr.1 hr.2,Finset.sum_add_distrib]
  rw [hlog q hq',hlog p hp] at hm
  have hpos (r : ℝ × ℝ) (hr : 0 < r.1 ∧ 1 ≤ r.2) (i : Fin n) :
      0 < distanceDensity r.1 r.2 (s.obs i ω) := by
    rw [distanceDensity,ite_eq_left (hd i)]
    unfold coefficient
    exact mul_pos (mul_pos (mul_pos (Real.rpow_pos_of_pos (inv_pos.mpr hr.1) _) (by linarith [hr.2]))
      (Real.rpow_pos_of_pos (hd i) _)) (Real.exp_pos _)
  have hle : Real.log (∏ i : Fin n, distanceDensity q.1 q.2 (s.obs i ω)) ≤
      Real.log (∏ i : Fin n,distanceDensity p.1 p.2 (s.obs i ω)) := by
    rw [Real.log_prod (fun i _ ↦ (hpos q hq' i).ne'),Real.log_prod (fun i _ ↦ (hpos p hp i).ne')]
    linarith
  exact (Real.log_le_log_iff (Finset.prod_pos fun i _ ↦ hpos q hq' i)
    (Finset.prod_pos fun i _ ↦ hpos p hp i)).mp hle


end Asymptotics.Endpoint.GEV

end
