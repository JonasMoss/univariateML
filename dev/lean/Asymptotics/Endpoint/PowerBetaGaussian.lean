module

public import Asymptotics.Endpoint.PowerBeta
public import Asymptotics.Uniform.CLT
public import Asymptotics.Basic.Empirical
public import Mathlib.Probability.CentralLimitTheorem
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction

set_option linter.style.header false

/-! # Gaussian endpoint regimes of the held-shape power-beta model -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint

/-- The crossing event at an arbitrary positive normalization. -/
@[expose] def gaussianCrossing {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (r : ℕ → ℝ) (n : ℕ) (v : ℝ) : Set Ω :=
  {ω | (¬ ∀ i : Fin n, s.obs i ω < 1 + v / r n) ∨
    0 < endpointScore α (fun i : Fin n ↦ s.obs i ω) (1 + v / r n)}

/-- Global crossing transfer, independent of the choice of positive rate. -/
theorem gaussian_limit_of_crossings {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω))
    (r : ℕ → ℝ) (hr : ∀ᶠ n in atTop, 0 < r n)
    (σ : ℝ≥0)
    (hcross : ∀ v, Tendsto (fun n ↦ P.real (gaussianCrossing s r n v)) atTop
      (𝓝 ((gaussianReal 0 σ).real (Ioi v)))) :
    TendstoInDistribution (fun n ω ↦ r n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 σ) := by
  apply Threshold.distribution_of_tails
    (fun n ↦ ((B.measurable_estimate n).sub_const 1).aemeasurable.const_mul _)
  intro v
  refine (hcross v).congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ), hr] with n hn hrn
  have hp : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  rw [measureReal_def, measureReal_def]
  apply congrArg ENNReal.toReal
  apply measure_congr
  filter_upwards [hp, hB n hn] with ω hw hm
  have hroot := (likelihood_max_iff hn hα _ hw _).mp hm
  change ((¬ ∀ i : Fin n, s.obs i ω < 1 + v / r n) ∨
    0 < endpointScore α (fun i : Fin n ↦ s.obs i ω) (1 + v / r n)) ↔
    v < r n * (B.estimate n ω - 1)
  rw [← endpoint_root_tail hn hα _ hw hroot.1 hroot.2, ← div_lt_iff₀' hrn]
  constructor <;> intro h <;> linarith

/-- Exact truncated inverse moments in the regular regime. -/
theorem gaussian_tail_inverse_moment {α M : ℝ} (hα : 1 < α) (hM : 0 < M)
    (hM1 : M ≤ 1) (k : ℕ) (hk : (k : ℝ) < α) :
    (∫ y in Ioi M, (y⁻¹)^k ∂scaledDistanceLaw α 1) =
      α * ((1 - M^(α-(k:ℝ)))/(α-(k:ℝ))) := by
  rw [scaledDistance_tail_moment hα hM hM1 k,
    integral_rpow (Or.inl (by linarith)),
    show α-1-(k:ℝ)+1 = α-(k:ℝ) by ring, Real.one_rpow, div_one, Real.one_rpow]

/-- Untruncated inverse moments, whenever the power is integrable. -/
theorem gaussian_inverse_moment {α : ℝ} (hα : 1 < α) (k : ℕ)
    (hk : (k : ℝ) < α) :
    (∫ y, (y⁻¹)^k ∂scaledDistanceLaw α 1) = α / (α-(k:ℝ)) := by
  rw [scaledDistanceLaw_density hα (by norm_num : (0:ℝ)<1),
    integral_withDensity_eq_integral_toReal_smul (by fun_prop)
      (ae_of_all _ fun y ↦ ENNReal.ofReal_lt_top) _]
  have he : (∫ y in Ioc (0:ℝ) 1,
      (ENNReal.ofReal (α * y^(α-1)/1^α)).toReal • (y⁻¹)^k) =
      ∫ y in Ioc (0:ℝ) 1, α * y^(α-1-(k:ℝ)) := by
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
    have hy0 : 0 < y := hy.1
    rw [Real.one_rpow, div_one, ENNReal.toReal_ofReal
      (mul_nonneg (by linarith) (Real.rpow_nonneg hy0.le _)), smul_eq_mul]
    have hp : (y⁻¹)^k = y ^ (-(k:ℝ)) := by
      rw [Real.rpow_neg hy0.le, Real.rpow_natCast, inv_pow]
    rw [hp, mul_assoc, ← Real.rpow_add hy0]
    ring_nf
  rw [he, ← intervalIntegral.integral_of_le (by norm_num : (0:ℝ) ≤ 1),
    intervalIntegral.integral_const_mul, integral_rpow (Or.inl (by linarith)),
    show α-1-(k:ℝ)+1 = α-(k:ℝ) by ring,
    Real.one_rpow, Real.zero_rpow (by linarith : α-(k:ℝ) ≠ 0), sub_zero]
  ring

/-- The inverse powers used in the preceding moment computations
are genuinely integrable, not merely totalized Bochner integrals. -/
theorem gaussian_inverse_integrable {α : ℝ} (hα : 1 < α) (k : ℕ)
    (hk : (k : ℝ) < α) :
    Integrable (fun y ↦ (y⁻¹)^k) (scaledDistanceLaw α 1) := by
  rw [scaledDistanceLaw_density hα (by norm_num : (0:ℝ)<1),
    integrable_withDensity_iff_integrable_smul' (by fun_prop)
      (ae_of_all _ fun y ↦ ENNReal.ofReal_lt_top)]
  apply (show Integrable (fun y : ℝ ↦ α * y^(α-1-(k:ℝ)))
      (volume.restrict (Ioc 0 1)) from
    ((intervalIntegral.intervalIntegrable_rpow' (show -1 < α-1-(k:ℝ) by linarith)
      (a := 0) (b := 1)).1.const_mul α)).congr
  filter_upwards [ae_restrict_mem measurableSet_Ioc] with y hy
  have hy0 : 0 < y := hy.1
  rw [Real.one_rpow, div_one, ENNReal.toReal_ofReal
    (mul_nonneg (by linarith) (Real.rpow_nonneg hy0.le _)), smul_eq_mul]
  have hp : (y⁻¹)^k = y ^ (-(k:ℝ)) := by
    rw [Real.rpow_neg hy0.le, Real.rpow_natCast, inv_pow]
  rw [hp, mul_assoc, ← Real.rpow_add hy0]
  ring_nf

/-- The truth score as a function of distance from the edge. -/
@[expose] noncomputable def distanceScore (α d : ℝ) : ℝ := (α-1)*d⁻¹-α

private theorem scaledDistance_one_probability {α : ℝ} (hα : 0 < α) :
    IsProbabilityMeasure (scaledDistanceLaw α 1) := by
  let := distanceLaw_probability hα
  unfold scaledDistanceLaw
  infer_instance

/-- Exact zero mean of the truth score, including at the critical edge. -/
theorem distanceScore_mean {α : ℝ} (hα : 1 < α) :
    (∫ d, distanceScore α d ∂scaledDistanceLaw α 1) = 0 := by
  let := scaledDistance_one_probability (show 0 < α by linarith)
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) (scaledDistanceLaw α 1) := by
    simpa using gaussian_inverse_integrable hα 1 (by simpa using hα)
  have hm : (∫ d, d⁻¹ ∂scaledDistanceLaw α 1) = α/(α-1) := by
    simpa using gaussian_inverse_moment hα 1 (by simpa using hα)
  unfold distanceScore
  rw [integral_sub (hi.const_mul _) (integrable_const _), integral_const_mul, hm,
    integral_const]
  simp only [probReal_univ, smul_eq_mul, one_mul]
  field_simp
  ring

/-- The regular information is the actual second moment, in the endpoint chart. -/
theorem distanceScore_second {α : ℝ} (hα : 2 < α) :
    (∫ d, (distanceScore α d)^2 ∂scaledDistanceLaw α 1) = α/(α-2) := by
  have hα' : 1 < α := by linarith
  let := scaledDistance_one_probability (show 0 < α by linarith)
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) (scaledDistanceLaw α 1) := by
    simpa using gaussian_inverse_integrable hα' 1 (by simpa using hα')
  have hj := gaussian_inverse_integrable hα' 2 (by simpa using hα)
  have hm : (∫ d, d⁻¹ ∂scaledDistanceLaw α 1) = α/(α-1) := by
    simpa using gaussian_inverse_moment hα' 1 (by simpa using hα')
  have hs : (∫ d, (d⁻¹)^2 ∂scaledDistanceLaw α 1) = α/(α-2) := by
    simpa using gaussian_inverse_moment hα' 2 (by simpa using hα)
  simp_rw [distanceScore, show ∀ d : ℝ, ((α-1)*d⁻¹-α)^2 =
      (α-1)^2*(d⁻¹)^2 - (2*α*(α-1))*d⁻¹ + α^2 by intro d; ring]
  rw [integral_add (f := fun d : ℝ ↦ (α-1)^2*d⁻¹^2 - (2*α*(α-1))*d⁻¹)
      ((hj.const_mul _).sub (hi.const_mul _)) (integrable_const _),
    integral_sub (f := fun d : ℝ ↦ (α-1)^2*d⁻¹^2) (hj.const_mul _) (hi.const_mul _), integral_const_mul,
    integral_const_mul, hs, hm, integral_const]
  simp only [probReal_univ, smul_eq_mul, one_mul]
  field_simp
  ring

/-- Reflection recovers the true distance law from the observation law. -/
theorem powerBeta_distance_law {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {α : ℝ} (s : IIDSample P (powerBetaLaw α)) (i : ℕ) :
    HasLaw (fun ω ↦ 1-s.obs i ω) (scaledDistanceLaw α 1) P := by
  have he : (powerBetaLaw α).map (fun x ↦ 1-x) = scaledDistanceLaw α 1 := by
    unfold powerBetaLaw scaledDistanceLaw
    rw [Measure.map_map (by fun_prop) (by fun_prop)]
    congr 1
    funext d
    simp
  exact (show HasLaw (fun x : ℝ ↦ 1-x) (scaledDistanceLaw α 1) (powerBetaLaw α)
    from ⟨by fun_prop, he⟩).comp (s.law i)

/-- The ordinary iid score CLT for the regular regime, standardized to
unit variance. -/
theorem regular_truth_score_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ *
      ∑ i ∈ Finset.range n, distanceScore α (1-s.obs i ω) / Real.sqrt (α/(α-2)))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  let I := α/(α-2)
  have hI : 0 < I := div_pos (by linarith) (by linarith)
  let f := fun d : ℝ ↦ distanceScore α d / Real.sqrt I
  have hf : Measurable f := by unfold f distanceScore; fun_prop
  let X := fun i ω ↦ f (1-s.obs i ω)
  have h0 : (∫ ω, X 0 ω ∂P) = 0 := by
    change (∫ ω, (f ∘ (fun ω ↦ 1-s.obs 0 ω)) ω ∂P) = 0
    rw [(powerBeta_distance_law s 0).integral_comp hf.aestronglyMeasurable]
    unfold f
    rw [integral_div, distanceScore_mean (by linarith), zero_div]
  have h1 : (∫ ω, (X 0 ω)^2 ∂P) = 1 := by
    change (∫ ω, (f (1-s.obs 0 ω))^2 ∂P) = 1
    rw [show (fun ω ↦ (f (1-s.obs 0 ω))^2) =
        (fun d ↦ (f d)^2) ∘ (fun ω ↦ 1-s.obs 0 ω) from rfl,
      (powerBeta_distance_law s 0).integral_comp (by fun_prop)]
    unfold f
    simp only [div_pow]
    rw [integral_div, distanceScore_second hα, Real.sq_sqrt hI.le]
    exact div_self hI.ne'
  have hg : Measurable (fun x : ℝ ↦ f (1-x)) := hf.comp (by fun_prop)
  have hind : iIndepFun X P := s.independent.comp (fun _ x ↦ f (1-x)) (fun _ ↦ hg)
  have hid : ∀ i, IdentDistrib (X i) (X 0) P P := fun i ↦ (s.identDistrib i 0).comp hg
  exact tendstoInDistribution_inv_sqrt_mul_sum
    (show HasLaw id (gaussianReal 0 1) (gaussianReal 0 1) from ⟨by fun_prop, Measure.map_id⟩)
    h0 h1 hind hid

/-- Exact logarithmic divergence of the critical truncated second moment. -/
theorem critical_tail_inverse_second {M : ℝ} (hM : 0 < M) (hM1 : M ≤ 1) :
    (∫ y in Ioi M, (y⁻¹)^2 ∂scaledDistanceLaw 2 1) = -2 * Real.log M := by
  rw [scaledDistance_tail_moment (by norm_num : (1:ℝ)<2) hM hM1 2]
  norm_num
  rw [show (fun y : ℝ ↦ y ^ (-1 : ℝ)) = (fun y ↦ y⁻¹) by funext y; rw [Real.rpow_neg_one], integral_inv (by
    rw [uIcc_of_le hM1]
    exact fun h ↦ hM.not_ge h.1)]
  rw [one_div, Real.log_inv]
  ring

/-- Exact endpoint score increment, without a third-moment assumption. -/
theorem endpointScore_shift {n : ℕ} (α : ℝ) (x : Fin n → ℝ) (h : ℝ)
    (hx : ∀ i, x i < 1) (hf : ∀ i, x i < 1+h) :
    endpointScore α x (1+h) =
      endpointScore α x 1 - h * ((α-1) * ∑ i, x i / ((1-x i)*(1+h-x i))) := by
  unfold endpointScore
  have he (i : Fin n) : x i / (1+h-x i) =
      x i / (1-x i) - h * (x i / ((1-x i)*(1+h-x i))) := by
    field_simp [(sub_pos.mpr (hx i)).ne', (sub_pos.mpr (hf i)).ne']
    ring
  simp_rw [he, Finset.sum_sub_distrib, ← Finset.mul_sum]
  ring

@[expose] noncomputable def regularRate (n : ℕ) : ℝ := Real.sqrt n
@[expose] noncomputable def criticalRate (n : ℕ) : ℝ := Real.sqrt ((n : ℝ) * Real.log n)

/-- If the shifted score has a Gaussian limit in the endpoint coordinate
and the infeasibility probability vanishes, the crossing probability converges. -/
theorem gaussian_crossing_of_score {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ}
    (s : IIDSample P (powerBetaLaw α)) (r : ℕ → ℝ) (v : ℝ)
    (a : ℕ → ℝ) (ha : ∀ᶠ n in atTop, 0 < a n)
    (σ : ℝ≥0) (hσ : σ ≠ 0)
    (hscore : TendstoInDistribution
      (fun n ω ↦ v + endpointScore α (fun i : Fin n ↦ s.obs i ω)
        (1 + v / r n) / a n) atTop id (fun _ ↦ P) (gaussianReal 0 σ))
    (hfeas : Tendsto (fun n ↦ P.real {ω | ¬ ∀ i : Fin n,
      s.obs i ω < 1 + v / r n}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P.real (gaussianCrossing s r n v)) atTop
      (𝓝 ((gaussianReal 0 σ).real (Ioi v))) := by
  let X := fun n ω ↦ v + endpointScore α (fun i : Fin n ↦ s.obs i ω)
        (1 + v / r n) / a n
  let E := fun n ↦ {ω | 0 < endpointScore α (fun i : Fin n ↦ s.obs i ω)
      (1 + v / r n)}
  let F := fun n ↦ {ω | ¬ ∀ i : Fin n, s.obs i ω < 1 + v / r n}
  let := nullSingletonClass_gaussianReal (μ := 0) hσ
  have hb : (gaussianReal 0 σ) (frontier (Ioi v)) = 0 := by
    rw [frontier_Ioi, measure_singleton]
  have hh := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto'
    hscore.tendsto (E := Ioi v) (by simpa only [ProbabilityMeasure.coe_mk, Measure.map_id] using hb)
  simp only [ProbabilityMeasure.coe_mk, Measure.map_id] at hh
  have hh' := (ENNReal.continuousAt_toReal (measure_ne_top (gaussianReal 0 σ) (Ioi v))).tendsto.comp hh
  have he : Tendsto (fun n ↦ P.real (E n)) atTop
      (𝓝 ((gaussianReal 0 σ).real (Ioi v))) := by
    refine (show Tendsto (fun n ↦ ((P.map (X n)) (Ioi v)).toReal) atTop
      (𝓝 ((gaussianReal 0 σ).real (Ioi v))) from by
        simpa [Measure.map_id, measureReal_def, X, Function.comp_def] using hh').congr' ?_
    filter_upwards [ha] with n hn
    rw [Measure.map_apply_of_aemeasurable (hscore.forall_aemeasurable n) measurableSet_Ioi,
      measureReal_def]
    apply congrArg ENNReal.toReal
    apply congrArg (fun S : Set Ω ↦ P S)
    ext ω
    change v < v + endpointScore α (fun i : Fin n ↦ s.obs i ω)
        (1 + v / r n) / a n ↔ _
    change _ ↔ 0 < endpointScore α (fun i : Fin n ↦ s.obs i ω) (1 + v / r n)
    rw [lt_add_iff_pos_right, div_pos_iff_of_pos_right hn]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' he (by simpa only [add_zero] using he.add hfeas)
  · exact Filter.Eventually.of_forall fun n ↦ measureReal_mono (show E n ⊆ gaussianCrossing s r n v from
      fun _ h ↦ Or.inr h)
  · exact Filter.Eventually.of_forall fun n ↦ by
      change P.real (F n ∪ E n) ≤ P.real (E n) + P.real (F n)
      simpa [add_comm] using measureReal_union_le (μ := P) (F n) (E n)

/-- A finite-sample union bound for loss of edge clearance. The strict
threshold avoids a separate atom-at-the-boundary calculation. -/
theorem clearance_failure_bound {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (n : ℕ) {t : ℝ} (ht : 0 < t) (ht1 : t ≤ 1) :
    P.real {ω | ∃ i : Fin n, 1-s.obs i ω < t} ≤ (n:ℝ)*t^α := by
  let μ := powerBetaLaw α
  let := powerBetaLaw_probability (show 0 < α by linarith)
  have hm : μ.real (Ioi (1-t)) = t^α := by
    unfold μ powerBetaLaw
    rw [measureReal_def, Measure.map_apply (by fun_prop) measurableSet_Ioi]
    have he : (fun d : ℝ ↦ 1-d) ⁻¹' Ioi (1-t) = Iio t := by
      ext d
      simp only [mem_preimage, mem_Ioi, mem_Iio]
      constructor <;> intro h <;> linarith
    rw [he, ← measureReal_def, distanceLaw_tail (by linarith) ht ht1]
  have hset : {ω | ∃ i : Fin n, 1-s.obs i ω < t} =
      ⋃ i : Fin n, s.obs i ⁻¹' Ioi (1-t) := by
    ext ω
    simp only [mem_ofPred_eq, mem_iUnion, mem_preimage, mem_Ioi]
    exact exists_congr fun i ↦ by constructor <;> intro h <;> linarith
  rw [hset, measureReal_def]
  have hprob (i : Fin n) : P (s.obs i ⁻¹' Ioi (1-t)) = ENNReal.ofReal (t^α) := by
    rw [← Measure.map_apply_of_aemeasurable (s.law i).aemeasurable measurableSet_Ioi,
      (s.law i).map_eq, ← hm, measureReal_def, ENNReal.ofReal_toReal (measure_ne_top _ _)]
  have hbound := measure_iUnion_le (μ := P) (fun i : Fin n ↦ s.obs i ⁻¹' Ioi (1-t))
  simp_rw [hprob] at hbound
  rw [tsum_fintype, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hbound
  have htop : (n : ℝ≥0∞)*ENNReal.ofReal (t^α) ≠ ∞ := by simp [ENNReal.mul_ne_top]
  exact (ENNReal.toReal_mono htop hbound).trans_eq (by
    rw [ENNReal.toReal_mul, ENNReal.toReal_natCast, ENNReal.toReal_ofReal (Real.rpow_nonneg ht.le _)])

/-- Vanishing feasibility error follows from a vanishing expected number
of observations inside a slightly enlarged edge window. -/
theorem feasibility_of_rare_clearance {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (r : ℕ → ℝ) (v : ℝ)
    (hr : Tendsto r atTop atTop)
    (hm : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*((|v|+1)/r n)^α) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P.real {ω | ¬ ∀ i : Fin n,
      s.obs i ω < 1 + v / r n}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
  · exact Filter.Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [hr.eventually (eventually_gt_atTop (|v|+1))] with n hn
    have hp : 0 < |v|+1 := by positivity
    have hrn : 0 < r n := hp.trans hn
    have ht : 0 < (|v|+1)/r n := div_pos hp hrn
    have ht1 : (|v|+1)/r n ≤ 1 := (div_le_one₀ hrn).mpr hn.le
    apply (measureReal_mono (show {ω | ¬ ∀ i : Fin n,
        s.obs i ω < 1 + v/r n} ⊆ {ω | ∃ i : Fin n,
          1-s.obs i ω < (|v|+1)/r n} from ?_)).trans
      (clearance_failure_bound hα s n ht ht1)
    intro ω hω
    push Not at hω
    obtain ⟨i,hi⟩ := hω
    refine ⟨i,?_⟩
    have h : -v/r n < (|v|+1)/r n := (div_lt_div_iff_of_pos_right hrn).mpr
      (by linarith [neg_abs_le v])
    rw [neg_div] at h
    linarith

theorem regularRate_atTop : Tendsto regularRate atTop atTop :=
  Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop

theorem criticalRate_atTop : Tendsto criticalRate atTop atTop :=
  Real.tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop.atTop_mul_atTop₀
      (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop))

theorem regular_feasibility {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (v : ℝ) :
    Tendsto (fun n ↦ P.real {ω | ¬ ∀ i : Fin n,
      s.obs i ω < 1 + v / regularRate n}) atTop (𝓝 0) := by
  apply feasibility_of_rare_clearance (by linarith) s regularRate v regularRate_atTop
  have h := ((tendsto_rpow_neg_atTop (show 0 < α/2-1 by linarith)).comp
    tendsto_natCast_atTop_atTop).const_mul ((|v|+1)^α)
  rw [mul_zero] at h
  refine h.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  unfold regularRate
  rw [Real.div_rpow (by positivity) (Real.sqrt_nonneg _), Real.sqrt_eq_rpow,
    ← Real.rpow_mul hn'.le]
  simp only [Function.comp_apply, div_eq_mul_inv, ← Real.rpow_neg hn'.le]
  have he : -(α*2⁻¹-1) = 1 + -(1*2⁻¹*α) := by ring
  rw [he, Real.rpow_add hn', Real.rpow_one]
  ring

theorem critical_feasibility {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (powerBetaLaw 2)) (v : ℝ) :
    Tendsto (fun n ↦ P.real {ω | ¬ ∀ i : Fin n,
      s.obs i ω < 1 + v / criticalRate n}) atTop (𝓝 0) := by
  apply feasibility_of_rare_clearance (by norm_num) s criticalRate v criticalRate_atTop
  have hl := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop
  have h := hl.const_mul ((|v|+1)^2)
  rw [mul_zero] at h
  refine h.congr' ?_
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast hn
  have hp : 0 < (n:ℝ)*Real.log n := mul_pos (by linarith) (Real.log_pos hn')
  unfold criticalRate
  rw [show (2:ℝ) = (2:ℕ) by norm_num, Real.rpow_natCast, div_pow, Real.sq_sqrt hp.le]
  simp only [Pi.inv_apply, Function.comp_apply]
  field_simp [show (n:ℝ) ≠ 0 by positivity, (Real.log_pos hn').ne']

/-- Exact sum representation of the truth score. -/
theorem endpointScore_truth_sum {n : ℕ} (α : ℝ) (x : Fin n → ℝ)
    (hx : ∀ i, x i < 1) :
    endpointScore α x 1 = ∑ i, distanceScore α (1-x i) := by
  unfold endpointScore distanceScore
  have he (i : Fin n) : x i / (1-x i) = (1-x i)⁻¹-1 := by
    field_simp [(sub_pos.mpr (hx i)).ne']
    ring
  simp_rw [he, Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
  ring

/-- The truth score divided by information times rate has precisely the
regular endpoint-limit variance. -/
theorem regular_truth_endpoint_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) :
    TendstoInDistribution (fun n ω ↦ endpointScore α (fun i : Fin n ↦ s.obs i ω) 1 /
      (α/(α-2)*regularRate n)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (Real.toNNReal ((α-2)/α))) := by
  let I := α/(α-2)
  have hI : 0 < I := div_pos (by linarith) (by linarith)
  let f := fun x : ℝ ↦ x / Real.sqrt I
  have hf : Continuous f := by unfold f; fun_prop
  have h := (regular_truth_score_clt hα s).continuous_comp hf
  have hm : (gaussianReal 0 1).map f =
      gaussianReal 0 (Real.toNNReal ((α-2)/α)) := by
    unfold f
    rw [gaussianReal_map_div_const, zero_div]
    congr 1
    apply NNReal.eq
    change (1:ℝ) / (Real.sqrt I)^2 = ↑(Real.toNNReal ((α-2)/α))
    rw [Real.coe_toNNReal _ (by apply div_nonneg <;> linarith)]
    rw [Real.sq_sqrt hI.le]
    unfold I
    field_simp
  have h' : TendstoInDistribution (fun (n : ℕ) ω ↦ f ((Real.sqrt n)⁻¹ *
      ∑ i ∈ Finset.range n, distanceScore α (1-s.obs i ω) / Real.sqrt I))
      atTop id (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal ((α-2)/α))) := by
    refine ⟨h.forall_aemeasurable, aemeasurable_id, ?_⟩
    simpa only [Measure.map_id, hm, Function.comp_id, Function.comp_def, id_eq] using h.tendsto
  apply h'.congr _ (ae_of_all _ fun _ ↦ rfl)
  intro n
  have hs : ∀ᵐ ω ∂P, ∀ i : Fin n, s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (p := fun x : ℝ ↦ x < 1) (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.2
  filter_upwards [hs] with ω hw
  rw [endpointScore_truth_sum α _ hw, Fin.sum_univ_eq_sum_range (fun i ↦ distanceScore α (1-s.obs i ω))]
  unfold f regularRate
  rw [← Finset.sum_div]
  have hi : Real.sqrt I ^ 2 = I := Real.sq_sqrt hI.le
  calc
    _ = (∑ i ∈ Finset.range n, distanceScore α (1-s.obs i ω)) /
        (Real.sqrt I ^ 2 * Real.sqrt n) := by
      simp only [div_eq_mul_inv, mul_inv]
      ring
    _ = _ := by rw [hi]

/-- The unshifted negative derivative is integrable and has expectation I. -/
theorem regular_derivative_moment {α : ℝ} (hα : 2 < α) :
    Integrable (fun d ↦ (α-1)*(d⁻¹^2-d⁻¹)) (scaledDistanceLaw α 1) ∧
    (∫ d, (α-1)*(d⁻¹^2-d⁻¹) ∂scaledDistanceLaw α 1) = α/(α-2) := by
  have hα' : 1 < α := by linarith
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) (scaledDistanceLaw α 1) := by
    simpa using gaussian_inverse_integrable hα' 1 (by simpa using hα')
  have hj := gaussian_inverse_integrable hα' 2 (by simpa using hα)
  have hm : (∫ d, d⁻¹ ∂scaledDistanceLaw α 1) = α/(α-1) := by
    simpa using gaussian_inverse_moment hα' 1 (by simpa using hα')
  have hs : (∫ d, (d⁻¹)^2 ∂scaledDistanceLaw α 1) = α/(α-2) := by
    simpa using gaussian_inverse_moment hα' 2 (by simpa using hα)
  refine ⟨(hj.sub hi).const_mul _,?_⟩
  rw [integral_const_mul, integral_sub hj hi, hs, hm]
  field_simp
  ring

/-- Empirical average of the negative derivative at truth. -/
theorem regular_derivative_lln {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) :
    TendstoInMeasure P (fun n ω ↦ (α-1)*(∑ i : Fin n,
      s.obs i ω / (1-s.obs i ω)^2) / n) atTop (fun _ ↦ α/(α-2)) := by
  let f := fun d : ℝ ↦ (α-1)*(d⁻¹^2-d⁻¹)
  have hf : Measurable f := by unfold f; fun_prop
  let X := fun (i : ℕ) ω ↦ f (1-s.obs i ω)
  have hX : Integrable (X 0) P :=
    (powerBeta_distance_law s 0).integrable_comp (regular_derivative_moment hα).1
  have hg : Measurable (fun x : ℝ ↦ f (1-x)) := hf.comp (by fun_prop)
  have hind : iIndepFun X P := s.independent.comp (fun _ x ↦ f (1-x)) (fun _ ↦ hg)
  have hid : ∀ i, IdentDistrib (X i) (X 0) P P := fun i ↦ (s.identDistrib i 0).comp hg
  have hmean : (∫ ω, X 0 ω ∂P) = α/(α-2) := by
    change (∫ ω, (f ∘ (fun ω ↦ 1-s.obs 0 ω)) ω ∂P) = _
    rw [(powerBeta_distance_law s 0).integral_comp hf.aestronglyMeasurable]
    exact (regular_derivative_moment hα).2
  have h := strong_law_ae X hX (fun _ _ hij ↦ hind.indepFun hij) hid
  rw [hmean] at h
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    apply AEMeasurable.aestronglyMeasurable
    have hm (i : Fin n) := (s.law i).aemeasurable
    fun_prop
  have hs : ∀ᵐ ω ∂P, ∀ i : ℕ, s.obs i ω < 1 := by
    apply ae_all_iff.mpr
    intro i
    apply (s.law i).ae_iff (p := fun x : ℝ ↦ x < 1) (by fun_prop) |>.mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.2
  filter_upwards [h, hs] with ω hw hsω
  apply hw.congr
  intro n
  unfold X f
  simp only [smul_eq_mul]
  rw [Fin.sum_univ_eq_sum_range (fun i ↦ s.obs i ω / (1-s.obs i ω)^2)]
  have he (i : ℕ) : (α-1)*((1-s.obs i ω)⁻¹^2-(1-s.obs i ω)⁻¹) =
      (α-1)*(s.obs i ω/(1-s.obs i ω)^2) := by
    field_simp [(sub_pos.mpr (hsω i)).ne']
    ring
  simp_rw [he, ← Finset.mul_sum]
  ring

/-- A relative clearance bound controls the derivative error without
requiring a third inverse moment. -/
theorem shifted_derivative_error {x h δ : ℝ} (hx : 0 < x) (hx1 : x < 1)
    (hδ : 0 ≤ δ) (hδ2 : δ ≤ 1/2) (hh : |h| ≤ δ*(1-x)) :
    |x/((1-x)*(1+h-x)) - x/(1-x)^2| ≤ 2*δ*(x/(1-x)^2) := by
  have hd : 0 < 1-x := by linarith
  have hf : (1-x)/2 ≤ 1+h-x := by
    nlinarith [neg_abs_le h, mul_le_mul_of_nonneg_right hδ2 hd.le]
  have hfp : 0 < 1+h-x := by linarith
  have he : x/((1-x)*(1+h-x)) - x/(1-x)^2 =
      (-h/(1+h-x))*(x/(1-x)^2) := by
    field_simp [hd.ne',hfp.ne']
    ring
  rw [he, abs_mul, abs_div, abs_neg, abs_of_pos hfp,
    abs_of_nonneg (div_nonneg hx.le (sq_nonneg _))]
  apply mul_le_mul_of_nonneg_right _ (div_nonneg hx.le (sq_nonneg _))
  apply (div_le_iff₀ hfp).mpr
  exact hh.trans (by nlinarith [mul_le_mul_of_nonneg_left hf (show 0 ≤ 2*δ by positivity)])

theorem shifted_derivative_sum_error {n : ℕ} {α h δ : ℝ} (hα : 1 < α)
    (x : Fin n → ℝ) (hx : ∀ i, 0 < x i) (hx1 : ∀ i, x i < 1)
    (hδ : 0 ≤ δ) (hδ2 : δ ≤ 1/2) (hh : ∀ i, |h| ≤ δ*(1-x i)) :
    |(α-1)*(∑ i, x i/((1-x i)*(1+h-x i))) -
      (α-1)*(∑ i, x i/(1-x i)^2)| ≤
      2*δ*((α-1)*(∑ i, x i/(1-x i)^2)) := by
  rw [← mul_sub, abs_mul, abs_of_pos (sub_pos.mpr hα), ← Finset.sum_sub_distrib]
  calc
    _ ≤ (α-1)*∑ i, |x i/((1-x i)*(1+h-x i))-x i/(1-x i)^2| :=
      mul_le_mul_of_nonneg_left (Finset.abs_sum_le_sum_abs _ _) (by linarith)
    _ ≤ (α-1)*∑ i, 2*δ*(x i/(1-x i)^2) :=
      mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i _ ↦
        shifted_derivative_error (hx i) (hx1 i) hδ hδ2 (hh i)) (by linarith)
    _ = _ := by rw [← Finset.mul_sum]; ring

/-- A common crossing drift lemma for both Gaussian regimes. An empirical
derivative limit at the truth and vanishing fixed-shift infeasibility
control the shifted derivative by relative clearance. -/
theorem local_drift_of_derivative_lln {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 1 < α)
    (s : IIDSample P (powerBetaLaw α)) (v : ℝ)
    (r : ℕ → ℝ) (hrpos : ∀ᶠ n in atTop, 0 < r n)
    (I : ℝ) (hI : 0 < I)
    (hLLN : TendstoInMeasure P (fun n ω ↦ (α-1)*(∑ i : Fin n,
      s.obs i ω/(1-s.obs i ω)^2)/(r n)^2) atTop (fun _ ↦ I))
    (hfeas : ∀ u : ℝ, Tendsto (fun n ↦ P.real {ω | ¬ ∀ i : Fin n,
      s.obs i ω < 1+u/r n}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ v +
      (endpointScore α (fun i : Fin n ↦ s.obs i ω) (1+v/r n) -
        endpointScore α (fun i : Fin n ↦ s.obs i ω) 1) /
      (I*r n)) atTop 0 := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  let δ := min (1/2:ℝ) (ε/(8*(|v|+1)))
  have hδ : 0 < δ := by unfold δ; positivity
  have hδ2 : δ ≤ 1/2 := min_le_left _ _
  have hδε : δ ≤ ε/(8*(|v|+1)) := min_le_right _ _
  let K := (|v|+1)/δ
  have hK : 0 < K := by unfold K; positivity
  let A (n : ℕ) (ω : Ω) := (α-1)*(∑ i : Fin n,
      s.obs i ω / (1-s.obs i ω)^2) / (r n)^2
  let E (n : ℕ) := {ω | I*δ ≤ |A n ω-I|}
  let F (n : ℕ) := {ω | ¬ ∀ i : Fin n, s.obs i ω < 1 + (-K)/r n}
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) := by
    simpa only [Real.norm_eq_abs, E, A] using
      (tendstoInMeasure_iff_measureReal_norm.mp hLLN
        (I*δ) (mul_pos hI hδ))
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0) :=
    hfeas (-K)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hF)
  · exact Filter.Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [hrpos] with n hr
    have hn' : 0 < (r n)^2 := sq_pos_of_pos hr
    have hs : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω ∧ s.obs i ω < 1 := by
      apply ae_all_iff.mpr
      intro i
      exact (s.law i).ae_iff (by fun_prop) |>.mpr
        (powerBetaLaw_support (show 0 < α by linarith))
    have hsub : {ω | ε ≤ ‖v +
      (endpointScore α (fun i : Fin n ↦ s.obs i ω) (1+v/r n) -
        endpointScore α (fun i : Fin n ↦ s.obs i ω) 1) /
      (I*r n) - (0:ℝ)‖} ≤ᵐ[P] E n ∪ F n := by
      filter_upwards [hs] with ω hw
      intro hb
      by_contra hc
      have hA : |A n ω-I| < I*δ := lt_of_not_ge (fun h ↦ hc (Or.inl h))
      have hF' : ∀ i : Fin n, s.obs i ω < 1 + (-K)/r n :=
        not_not.mp (fun h ↦ hc (Or.inr h))
      have hh (i : Fin n) : |v/r n| ≤ δ*(1-s.obs i ω) := by
        rw [abs_div, abs_of_pos hr]
        have hd : K/r n < 1-s.obs i ω := by
          have hh := hF' i
          rw [neg_div] at hh
          linarith
        have he : δ*K = |v|+1 := by unfold K; field_simp
        have hmul := mul_lt_mul_of_pos_left hd hδ
        rw [← mul_div_assoc, he] at hmul
        exact (div_le_div_of_nonneg_right (by linarith : |v| ≤ |v|+1) hr.le).trans hmul.le
      have hf (i : Fin n) : s.obs i ω < 1+v/r n := by
        have hd : 0 < 1-s.obs i ω := by linarith [ (hw i).2 ]
        nlinarith [hh i, neg_abs_le (v/r n),
          mul_le_mul_of_nonneg_right hδ2 hd.le]
      let B := (α-1)*(∑ i : Fin n, s.obs i ω /
        ((1-s.obs i ω)*(1+v/r n-s.obs i ω))) / (r n)^2
      have hB : |B-A n ω| ≤ 2*δ*A n ω := by
        have h := shifted_derivative_sum_error (show 1 < α by linarith)
          (fun i : Fin n ↦ s.obs i ω) (fun i ↦ (hw i).1)
          (fun i ↦ (hw i).2) hδ.le hδ2 hh
        unfold B A
        rw [← sub_div, abs_div, abs_of_pos hn']
        exact (div_le_div_of_nonneg_right h hn'.le).trans_eq (by ring)
      have hAupper : A n ω ≤ (3/2)*I := by
        have := (abs_lt.mp hA).2
        nlinarith [mul_le_mul_of_nonneg_left hδ2 hI.le]
      have hBI : |B-I| ≤ 4*δ*I := by
        calc
          _ ≤ |B-A n ω|+|A n ω-I| := by
            rw [show B-I = (B-A n ω)+(A n ω-I) by ring]
            exact abs_add_le _ _
          _ ≤ _ := by nlinarith [hB, hA.le,
            mul_le_mul_of_nonneg_left hAupper (show 0 ≤ 2*δ by positivity)]
      have hshift : v +
          (endpointScore α (fun i : Fin n ↦ s.obs i ω) (1+v/r n) -
            endpointScore α (fun i : Fin n ↦ s.obs i ω) 1) /
          (I*r n) = v*(I-B)/I := by
        rw [endpointScore_shift α _ _ (fun i ↦ (hw i).2) hf]
        let C := (α-1)*(∑ i : Fin n, s.obs i ω /
          ((1-s.obs i ω)*(1+v/r n-s.obs i ω)))
        let G := endpointScore α (fun i : Fin n ↦ s.obs i ω) 1
        change v + (G - v/r n*C-G)/(I*r n) =
          v*(I-C/(r n)^2)/I
        field_simp [hI.ne',hr.ne']
        ring
      change ε ≤ ‖v + _ / (I*r n) - (0:ℝ)‖ at hb
      rw [sub_zero,hshift,Real.norm_eq_abs,abs_div,abs_mul,abs_of_pos hI,
        abs_sub_comm I B] at hb
      have hεle := (le_div_iff₀ hI).mp hb
      have hmul := mul_le_mul_of_nonneg_left hBI (abs_nonneg v)
      have hsmall : 4*δ*|v| < ε := by
        have hh := (le_div_iff₀ (show 0 < 8*(|v|+1) by positivity)).mp hδε
        nlinarith
      have := mul_lt_mul_of_pos_right hsmall hI
      nlinarith
    have hm := measure_mono_ae hsub
    have hm' := ENNReal.toReal_mono (measure_ne_top P _) hm
    exact hm'.trans (measureReal_union_le _ _)

/-- The regular local drift is minus information times v.
The exact shift identity reduces this to an integrable empirical derivative
and a relative denominator error on the clearance event. -/
theorem regular_local_drift {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦ v +
      (endpointScore α (fun i : Fin n ↦ s.obs i ω) (1+v/regularRate n) -
        endpointScore α (fun i : Fin n ↦ s.obs i ω) 1) /
      (α/(α-2)*regularRate n)) atTop 0 := by
  apply local_drift_of_derivative_lln (by linarith) s v regularRate
    (regularRate_atTop.eventually (eventually_gt_atTop 0)) _ (div_pos (by linarith) (by linarith))
    _ (regular_feasibility hα s)
  convert regular_derivative_lln hα s using 2
  funext ω
  rw [regularRate,Real.sq_sqrt (Nat.cast_nonneg _)]

/-- A slightly smaller-than-root-n cutoff, with vanishing excluded mass
and vanishing normalized maximum summand. This is Smith's logarithmic cutoff. -/
@[expose] noncomputable def criticalCutoff (n : ℕ) : ℝ :=
  if 2 ≤ n then (Real.sqrt ((n:ℝ)*Real.sqrt (Real.log n)))⁻¹ else 1

theorem criticalCutoff_pos (n : ℕ) : 0 < criticalCutoff n := by
  unfold criticalCutoff
  split_ifs with hn
  · have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
    exact inv_pos.mpr (Real.sqrt_pos.mpr (mul_pos (by linarith)
      (Real.sqrt_pos.mpr (Real.log_pos hn'))))
  · norm_num

theorem criticalCutoff_rare :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*criticalCutoff n ^ 2) atTop (𝓝 0) := by
  have h := (Real.tendsto_sqrt_atTop.comp
    (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop
  refine h.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hp : 0 < Real.sqrt (Real.log n) := Real.sqrt_pos.mpr (Real.log_pos hn')
  have hn0 : 0 < (n:ℝ) := by linarith
  simp only [criticalCutoff, ite_eq_left hn, Pi.inv_apply, Function.comp_apply, inv_pow,
    Real.sq_sqrt (mul_nonneg hn0.le hp.le)]
  field_simp [hn0.ne',hp.ne']

theorem criticalCutoff_tendsto_zero : Tendsto criticalCutoff atTop (𝓝 0) := by
  have h := (Real.tendsto_sqrt_atTop.comp
    (tendsto_natCast_atTop_atTop.atTop_mul_atTop₀
      (Real.tendsto_sqrt_atTop.comp
        (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)))).inv_tendsto_atTop
  refine h.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  simp [criticalCutoff, hn]

theorem criticalCutoff_lt_one : ∀ᶠ n in atTop, criticalCutoff n < 1 :=
  criticalCutoff_tendsto_zero.eventually (Iio_mem_nhds (by norm_num))

/-- Exact cutoff mass and size are compatible with a row CLT: the largest
retained inverse distance divided by the critical rate vanishes. -/
theorem criticalCutoff_normalized_bound :
    Tendsto (fun n ↦ (criticalCutoff n)⁻¹/criticalRate n) atTop (𝓝 0) := by
  have h := (Real.tendsto_sqrt_atTop.comp (Real.tendsto_sqrt_atTop.comp
      (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop))).inv_tendsto_atTop
  refine h.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl := Real.log_pos hn'
  have hs := Real.sqrt_pos.mpr hl
  simp only [criticalCutoff, ite_eq_left hn, inv_inv, criticalRate,
    Pi.inv_apply, Function.comp_apply]
  rw [Real.sqrt_mul hn0.le, Real.sqrt_mul hn0.le]
  have hss := Real.sqrt_pos.mpr hs
  have hsq := Real.sq_sqrt hs.le
  field_simp [hs.ne',hss.ne',(Real.sqrt_pos.mpr hn0).ne']
  nlinarith

theorem criticalCutoff_log_ratio :
    Tendsto (fun (n : ℕ) ↦ -2*Real.log (criticalCutoff n)/Real.log n)
      atTop (𝓝 1) := by
  have hl := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have h := (Real.isLittleO_log_id_atTop.tendsto_div_nhds_zero.comp hl).const_mul (1/2:ℝ)
  have h' := h.const_add 1
  simp only [mul_zero, add_zero] at h'
  refine h'.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl0 := Real.log_pos hn'
  have hs := Real.sqrt_pos.mpr hl0
  simp only [criticalCutoff, ite_eq_left hn, Function.comp_apply, id_eq, Real.log_inv,
    Real.log_sqrt (mul_nonneg hn0.le hs.le)]
  rw [Real.log_mul hn0.ne' hs.ne', Real.log_sqrt hl0.le]
  field_simp [hl0.ne']

/-- Critical truncated raw moments; the logarithmic second moment is the
source of the nonstandard rate. -/
theorem critical_truncated_moments {M : ℝ} (hM : 0 < M) (hM1 : M ≤ 1) :
    (∫ y, tailInverse M y ∂scaledDistanceLaw 2 1) = 2*(1-M) ∧
    (∫ y, (tailInverse M y)^2 ∂scaledDistanceLaw 2 1) = -2*Real.log M ∧
    (∫ y, (tailInverse M y)^4 ∂scaledDistanceLaw 2 1) = M⁻¹^2-1 := by
  refine ⟨?_,?_,?_⟩
  · rw [tailInverse_integral (by norm_num : (1:ℝ)<2) hM hM1]
    norm_num
  · have he : (fun y ↦ (tailInverse M y)^2) =
        (Ioi M).indicator (fun y : ℝ ↦ (y⁻¹)^2) := by
      funext y
      by_cases hy : y ∈ Ioi M <;> simp [tailInverse, hy]
    rw [he, integral_indicator measurableSet_Ioi, critical_tail_inverse_second hM hM1]
  · have he : (fun y ↦ (tailInverse M y)^4) =
        (Ioi M).indicator (fun y : ℝ ↦ (y⁻¹)^4) := by
      funext y
      by_cases hy : y ∈ Ioi M <;> simp [tailInverse, hy]
    rw [he, integral_indicator measurableSet_Ioi,
      scaledDistance_tail_moment (by norm_num : (1:ℝ)<2) hM hM1 4]
    rw [Nat.cast_ofNat, show (2:ℝ)-1-4 = -3 by norm_num,
      Real.one_rpow, div_one, integral_rpow (Or.inr ⟨by norm_num, by
        rw [uIcc_of_le hM1]
        exact fun h ↦ hM.not_ge h.1⟩),
      show (-3:ℝ)+1 = -2 by norm_num, Real.one_rpow,
      Real.rpow_neg hM.le, show (2:ℝ) = (2:ℕ) by norm_num, Real.rpow_natCast, inv_pow]
    ring

/-- Scalar row-iid CLT, derived from the row characteristic function theorem
with Lindeberg checked by a uniform bound on normalized single terms. -/
theorem bounded_row_scalar_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    (Y : ℕ → ℕ → Ω → ℝ)
    (hind : ∀ n, iIndepFun (Y n) P)
    (hid : ∀ n i, IdentDistrib (Y n i) (Y n 0) P P)
    (h2 : ∀ n, MemLp (Y n 0) 2 P)
    (h0 : ∀ n, (∫ ω, Y n 0 ω ∂P) = 0)
    (hv : Tendsto (fun n ↦ ∫ ω, (Y n 0 ω)^2 ∂P) atTop (𝓝 1))
    (K : ℕ → ℝ) (hK : Tendsto K atTop (𝓝 0))
    (hb : ∀ᶠ n in atTop, ∀ ω, |Uniform.scale n * Y n 0 ω| ≤ K n) :
    TendstoInDistribution (fun n ω ↦ Uniform.scale n * ∑ i ∈ Finset.range n, Y n i ω)
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  have hm (n : ℕ) : AEMeasurable
      (fun ω ↦ Uniform.scale n * ∑ i ∈ Finset.range n, Y n i ω) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (hid n i).aemeasurable_fst).const_mul _
  refine ⟨hm, aemeasurable_id, ?_⟩
  apply ProbabilityMeasure.tendsto_iff_tendsto_charFun.mpr
  intro t
  let Z := fun n ω ↦ t*Y n 0 ω
  have hz : ∀ n, MemLp (Z n) 2 P := fun n ↦ (h2 n).const_mul t
  have hm0 (n : ℕ) : (∫ ω, Z n ω ∂P) = 0 := by
    unfold Z
    rw [integral_const_mul, h0 n, mul_zero]
  have hv' : Tendsto (fun n ↦ ∫ ω, (Z n ω)^2 ∂P) atTop (𝓝 (t^2)) := by
    simp only [Z, mul_pow, integral_const_mul]
    simpa only [mul_one] using hv.const_mul (t^2)
  have hL : Uniform.Lindeberg (fun _ ↦ P) Z := by
    intro δ hδ
    refine tendsto_const_nhds.congr' ?_
    have hh := (hK.const_mul |t|).eventually (Iio_mem_nhds (by simpa using hδ))
    filter_upwards [hb,hh,eventually_gt_atTop (0:ℕ)] with n hn hs hn0
    have hr : 0 < Real.sqrt (n:ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
    have he : {ω | δ*Real.sqrt (n:ℝ) < |Z n ω|} = ∅ := by
      ext ω
      simp only [mem_ofPred_eq, mem_empty_iff_false, iff_false]
      intro h
      have h' := hn ω
      rw [Uniform.scale, abs_mul, abs_of_pos (inv_pos.mpr hr)] at h'
      have hh' : |Y n 0 ω| ≤ K n * Real.sqrt (n:ℝ) := by
        rw [← div_eq_inv_mul] at h'
        exact (div_le_iff₀ hr).mp h'
      have hm := mul_le_mul_of_nonneg_left hh' (abs_nonneg t)
      have hs' := mul_lt_mul_of_pos_right hs hr
      unfold Z at h
      rw [abs_mul] at h
      nlinarith
    simp [he]
  have h := Uniform.tendsto_charFun_row_pow (fun _ ↦ P) hz hm0 hv' hL
  simp only [ProbabilityMeasure.coe_mk, Measure.map_id, charFun_gaussianReal,
    Complex.ofReal_zero, mul_zero, zero_mul, zero_sub, NNReal.coe_one, Complex.ofReal_one, one_mul, ← neg_div]
  push_cast at h
  refine h.congr fun n ↦ ?_
  rw [show (fun ω ↦ Uniform.scale n * ∑ i ∈ Finset.range n, Y n i ω) =
      (fun ω ↦ (Real.sqrt (n:ℝ))⁻¹ * ∑ i ∈ Finset.range n, Y n i ω) from rfl,
    charFun_inv_sqrt_mul_sum (hind n) (hid n)]
  rw [charFun_map_mul_comp (hid n 0).aemeasurable_fst]
  simp [Uniform.scale, mul_comm]

@[expose] noncomputable def criticalTruncatedMean (n : ℕ) : ℝ :=
  ∫ y, tailInverse (criticalCutoff n) y ∂scaledDistanceLaw 2 1

@[expose] noncomputable def criticalRow (n : ℕ) (d : ℝ) : ℝ :=
  (tailInverse (criticalCutoff n) d - criticalTruncatedMean n) / Real.sqrt (Real.log n)

theorem criticalTruncatedMean_limit : Tendsto criticalTruncatedMean atTop (𝓝 2) := by
  have h := (tendsto_const_nhds (x := (1:ℝ))).sub criticalCutoff_tendsto_zero
  have h' := h.const_mul 2
  simp only [sub_zero, mul_one] at h'
  refine h'.congr' ?_
  filter_upwards [criticalCutoff_lt_one] with n hn
  exact (critical_truncated_moments (criticalCutoff_pos n) hn.le).1.symm

theorem criticalRow_memLp (n : ℕ) :
    MemLp (criticalRow n) 2 (scaledDistanceLaw 2 1) := by
  let := scaledDistance_one_probability (by norm_num : (0:ℝ)<2)
  have h := ((tailInverse_memLp (criticalCutoff_pos n) (scaledDistanceLaw 2 1)).sub
    (memLp_const (criticalTruncatedMean n))).const_mul (Real.sqrt (Real.log n))⁻¹
  refine MemLp.ae_eq (ae_of_all _ fun d ↦ ?_) h
  simp only [criticalRow, Pi.sub_apply, div_eq_mul_inv]
  ring

theorem criticalRow_mean (n : ℕ) :
    (∫ d, criticalRow n d ∂scaledDistanceLaw 2 1) = 0 := by
  let := scaledDistance_one_probability (by norm_num : (0:ℝ)<2)
  unfold criticalRow
  rw [integral_div, integral_sub
    ((tailInverse_memLp (criticalCutoff_pos n) _).integrable one_le_two) (integrable_const _),
    integral_const]
  simp [criticalTruncatedMean]

theorem criticalRow_second_limit :
    Tendsto (fun n ↦ ∫ d, (criticalRow n d)^2 ∂scaledDistanceLaw 2 1)
      atTop (𝓝 1) := by
  let := scaledDistance_one_probability (by norm_num : (0:ℝ)<2)
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hsmall := (criticalTruncatedMean_limit.pow 2).mul hlog.inv_tendsto_atTop
  simp only [mul_zero] at hsmall
  have h := criticalCutoff_log_ratio.sub hsmall
  rw [sub_zero] at h
  refine h.congr' ?_
  filter_upwards [criticalCutoff_lt_one, eventually_ge_atTop (2:ℕ)] with n hn hn2
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hlog0 := Real.log_pos hn'
  let m := criticalTruncatedMean n
  let f := tailInverse (criticalCutoff n)
  have hf := tailInverse_memLp (criticalCutoff_pos n) (scaledDistanceLaw 2 1)
  have hf2 := (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mp hf
  have hf1 := hf.integrable one_le_two
  change -2*Real.log (criticalCutoff n)/Real.log n - m^2*(Real.log n)⁻¹ =
    ∫ d, ((f d-m)/Real.sqrt (Real.log n))^2 ∂scaledDistanceLaw 2 1
  simp_rw [div_pow, Real.sq_sqrt hlog0.le,
    show ∀ d, (f d-m)^2 = f d^2-2*m*f d+m^2 by intro; ring]
  rw [integral_div, integral_add (f := fun d ↦ f d^2-2*m*f d)
      (hf2.sub (hf1.const_mul _)) (integrable_const _),
    integral_sub hf2 (hf1.const_mul _), integral_const_mul, integral_const]
  change _ = ((∫ d, f d^2 ∂scaledDistanceLaw 2 1) - 2*m*m + _)/_ 
  rw [(critical_truncated_moments (criticalCutoff_pos n) hn.le).2.1]
  simp only [probReal_univ, smul_eq_mul, one_mul]
  ring

/-- Row-CLT summand maximum after critical normalization. -/
theorem criticalRow_normalized_bound :
    ∀ᶠ n in atTop, ∀ d : ℝ, |Uniform.scale n * criticalRow n d| ≤
      (criticalCutoff n)⁻¹/criticalRate n + 3/criticalRate n := by
  filter_upwards [criticalTruncatedMean_limit.eventually
      (Ioo_mem_nhds (by norm_num : (0:ℝ)<2) (by norm_num : (2:ℝ)<3)),
    eventually_ge_atTop (2:ℕ)] with n hm hn d
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl := Real.log_pos hn'
  have hs := Real.sqrt_pos.mpr hl
  have hr : 0 < criticalRate n := Real.sqrt_pos.mpr (mul_pos hn0 hl)
  have h1 : 0 ≤ tailInverse (criticalCutoff n) d ∧
      tailInverse (criticalCutoff n) d ≤ (criticalCutoff n)⁻¹ := by
    by_cases hd : d ∈ Ioi (criticalCutoff n)
    · have hd' : 0 < d := (criticalCutoff_pos n).trans hd
      simp only [tailInverse,indicator_of_mem hd]
      exact ⟨inv_nonneg.mpr hd'.le,
        (inv_le_inv₀ hd' (criticalCutoff_pos n)).mpr hd.le⟩
    · simp only [tailInverse, indicator_of_notMem hd, le_refl, true_and]
      exact inv_nonneg.mpr (criticalCutoff_pos n).le
  have he : Uniform.scale n * criticalRow n d =
      (tailInverse (criticalCutoff n) d-criticalTruncatedMean n)/criticalRate n := by
    unfold Uniform.scale criticalRow criticalRate
    rw [Real.sqrt_mul hn0.le]
    ring
  rw [he, abs_div, abs_of_pos hr, ← add_div]
  apply div_le_div_of_nonneg_right _ hr.le
  exact (abs_sub _ _).trans (by
    rw [abs_of_nonneg h1.1, abs_of_pos hm.1]
    linarith [h1.2,hm.2])

/-- Critical CLT for the centered truncated inverses, before removing the cutoff. -/
theorem critical_truncated_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInDistribution (fun n ω ↦ Uniform.scale n *
      ∑ i ∈ Finset.range n, criticalRow n (1-s.obs i ω))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  let Y := fun n i ω ↦ criticalRow n (1-s.obs i ω)
  have hm (n : ℕ) : Measurable (criticalRow n) :=
    ((measurable_tailInverse _).sub_const _).div_const _
  have hg (n : ℕ) : Measurable (fun x : ℝ ↦ criticalRow n (1-x)) :=
    (hm n).comp (by fun_prop)
  apply bounded_row_scalar_clt Y
    (fun n ↦ s.independent.comp (fun _ x ↦ criticalRow n (1-x)) (fun _ ↦ hg n))
    (fun n i ↦ (s.identDistrib i 0).comp (hg n))
    (fun n ↦ (powerBeta_distance_law s 0).memLp_fun_comp (criticalRow_memLp n))
    _ _ (fun n ↦ (criticalCutoff n)⁻¹/criticalRate n + 3/criticalRate n) _ _
  · intro n
    exact ((powerBeta_distance_law s 0).integral_comp (hm n).aestronglyMeasurable).trans
      (criticalRow_mean n)
  · refine criticalRow_second_limit.congr fun n ↦ ?_
    exact ((powerBeta_distance_law s 0).integral_comp
      ((hm n).pow_const 2).aestronglyMeasurable).symm
  · have h := criticalCutoff_normalized_bound.add
      (criticalRate_atTop.inv_tendsto_atTop.const_mul 3)
    simpa [div_eq_mul_inv] using h
  · filter_upwards [criticalRow_normalized_bound] with n hn ω
    exact hn _

theorem critical_cutoff_failure {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (powerBetaLaw 2)) :
    Tendsto (fun n ↦ P.real {ω | ∃ i : Fin n, 1-s.obs i ω ≤ criticalCutoff n})
      atTop (𝓝 0) := by
  have h := criticalCutoff_rare.const_mul 4
  rw [mul_zero] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
  · exact Filter.Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [criticalCutoff_tendsto_zero.eventually
      (Iio_mem_nhds (by norm_num : (0:ℝ)<1/2))] with n hn
    have ht := criticalCutoff_pos n
    calc
      _ ≤ P.real {ω | ∃ i : Fin n, 1-s.obs i ω < 2*criticalCutoff n} :=
        measureReal_mono (fun ω h ↦ by
          obtain ⟨i,hi⟩ := h
          exact ⟨i,by linarith⟩)
      _ ≤ (n:ℝ)*(2*criticalCutoff n)^(2:ℝ) :=
        clearance_failure_bound (by norm_num) s n (by positivity) (by linarith)
      _ = _ := by
        rw [show (2:ℝ) = (2:ℕ) by norm_num, Real.rpow_natCast]
        ring

theorem critical_centering_error :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*2*criticalCutoff n/criticalRate n)
       atTop (𝓝 0) := by
  have h := (Real.continuous_sqrt.continuousAt.tendsto.comp criticalCutoff_rare).mul
    ((Real.tendsto_sqrt_atTop.comp
      (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop)).inv_tendsto_atTop)
  have h' := h.const_mul 2
  simp only [Real.sqrt_zero, mul_zero] at h'
  refine h'.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl := Real.log_pos hn'
  have ht := criticalCutoff_pos n
  simp only [Function.comp_apply, Pi.inv_apply, criticalRate]
  rw [Real.sqrt_mul hn0.le, Real.sqrt_sq ht.le, Real.sqrt_mul hn0.le]
  field_simp [(Real.sqrt_pos.mpr hn0).ne',(Real.sqrt_pos.mpr hl).ne']
  nlinarith [Real.sq_sqrt hn0.le]

/-- The critical truth score CLT, with row truncation. -/
theorem critical_truth_score_clt {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInDistribution (fun n ω ↦ endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1 /
      criticalRate n) atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ (critical_truncated_clt s)
  · rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have he := critical_centering_error.eventually (Iio_mem_nhds hε)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (critical_cutoff_failure s)
    · exact Filter.Eventually.of_forall fun _ ↦ measureReal_nonneg
    · filter_upwards [he,criticalCutoff_lt_one,eventually_ge_atTop (2:ℕ)] with n hn hn1 hn2
      have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
      have hn0 : 0 < (n:ℝ) := by linarith
      have hl := Real.log_pos hn'
      have hr : 0 < criticalRate n := Real.sqrt_pos.mpr (mul_pos hn0 hl)
      have ht := criticalCutoff_pos n
      have hs : ∀ᵐ ω ∂P, ∀ i : Fin n, s.obs i ω < 1 := by
        apply ae_all_iff.mpr
        intro i
        apply (s.law i).ae_iff (p := fun x : ℝ ↦ x < 1) (by fun_prop) |>.mpr
        filter_upwards [powerBetaLaw_support (by norm_num : (0:ℝ)<2)] with x hx
        exact hx.2
      apply ENNReal.toReal_mono (measure_ne_top P _)
      apply measure_mono_ae
      filter_upwards [hs] with ω hw
      intro hb
      by_contra! hclear
      have htr (i : Fin n) : tailInverse (criticalCutoff n) (1-s.obs i ω) =
          (1-s.obs i ω)⁻¹ := by
        exact indicator_of_mem (show 1-s.obs i ω ∈ Ioi (criticalCutoff n) from hclear i) _
      have hm : criticalTruncatedMean n = 2*(1-criticalCutoff n) :=
        (critical_truncated_moments ht hn1.le).1
      have hnorm : Uniform.scale n * (Real.sqrt (Real.log n))⁻¹ =
          (criticalRate n)⁻¹ := by
        unfold Uniform.scale criticalRate
        rw [Real.sqrt_mul hn0.le, mul_inv]
      simp only [Pi.sub_apply, Pi.zero_apply, sub_zero, Real.norm_eq_abs] at hb
      rw [endpointScore_truth_sum 2 _ hw,
        ← Fin.sum_univ_eq_sum_range (fun i ↦ criticalRow n (1-s.obs i ω))] at hb
      have hz : Uniform.scale n * (∑ i : Fin n, criticalRow n (1-s.obs i ω)) =
          (∑ i : Fin n, ((1-s.obs i ω)⁻¹ - 2*(1-criticalCutoff n)))/criticalRate n := by
        simp_rw [criticalRow, htr,hm, ← Finset.sum_div, div_eq_mul_inv]
        rw [← mul_assoc] -- normalize below
        rw [mul_comm (Uniform.scale n), mul_assoc, hnorm]
      rw [hz] at hb
      simp only [distanceScore, show (2:ℝ)-1=1 by norm_num, one_mul] at hb
      rw [Finset.sum_sub_distrib, Finset.sum_sub_distrib, Finset.sum_const, Finset.sum_const,
        Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,nsmul_eq_mul, ← sub_div] at hb
      have hval : ((∑ i : Fin n, (1-s.obs i ω)⁻¹) - n*2 -
          ((∑ i : Fin n, (1-s.obs i ω)⁻¹) - n*(2*(1-criticalCutoff n))))/criticalRate n =
          -(n*2*criticalCutoff n/criticalRate n) := by ring
      rw [hval,abs_neg,abs_of_nonneg (by positivity : 0 ≤ (n:ℝ)*2*criticalCutoff n/criticalRate n)] at hb
      exact (not_lt_of_ge hb) hn
  · intro n
    unfold endpointScore
    have hm (i : Fin n) := (s.law i).aemeasurable
    fun_prop

@[expose] noncomputable def truncatedDerivative (M d : ℝ) :=
  (tailInverse M d)^2 - tailInverse M d

theorem tailInverse_bounds {M : ℝ} (hM : 0 < M) (d : ℝ) :
    0 ≤ tailInverse M d ∧ tailInverse M d ≤ M⁻¹ := by
  by_cases hd : d ∈ Ioi M
  · rw [tailInverse, indicator_of_mem hd]
    exact ⟨inv_nonneg.mpr (hM.trans hd).le, (inv_le_inv₀ (hM.trans hd) hM).mpr hd.le⟩
  · rw [tailInverse, indicator_of_notMem hd]
    exact ⟨le_rfl,inv_nonneg.mpr hM.le⟩

theorem truncatedDerivative_memLp {M : ℝ} (hM : 0 < M) :
    MemLp (truncatedDerivative M) 2 (scaledDistanceLaw 2 1) := by
  let := scaledDistance_one_probability (by norm_num : (0:ℝ)<2)
  apply memLp_of_bounded (a := -M⁻¹) (b := M⁻¹^2) _
    ((((measurable_tailInverse M).pow_const 2).sub (measurable_tailInverse M)).aestronglyMeasurable)
  filter_upwards with d
  have h := tailInverse_bounds hM d
  simp only [Pi.sub_apply, mem_Icc]
  constructor
  · linarith [sq_nonneg (tailInverse M d)]
  · exact (sub_le_self _ h.1).trans (pow_le_pow_left₀ h.1 h.2 2)

theorem truncatedDerivative_mean {M : ℝ} (hM : 0 < M) (hM1 : M ≤ 1) :
    (∫ d, truncatedDerivative M d ∂scaledDistanceLaw 2 1) =
      -2*Real.log M - 2*(1-M) := by
  let := scaledDistance_one_probability (by norm_num : (0:ℝ)<2)
  have h := tailInverse_memLp hM (scaledDistanceLaw 2 1)
  unfold truncatedDerivative
  rw [integral_sub ((memLp_two_iff_integrable_sq h.aestronglyMeasurable).mp h)
    (h.integrable one_le_two),
    (critical_truncated_moments hM hM1).1, (critical_truncated_moments hM hM1).2.1]

theorem truncatedDerivative_variance_bound {M : ℝ} (hM : 0 < M) (hM1 : M ≤ 1) :
    Var[truncatedDerivative M; scaledDistanceLaw 2 1] ≤
      2*(M⁻¹^2-1)+2*(-2*Real.log M) := by
  let := scaledDistance_one_probability (by norm_num : (0:ℝ)<2)
  let f := tailInverse M
  have hf : MemLp f 2 (scaledDistanceLaw 2 1) := tailInverse_memLp hM _
  have hf2 : MemLp (fun d ↦ f d^2) 2 (scaledDistanceLaw 2 1) := by
    apply memLp_of_bounded (a := 0) (b := M⁻¹^2) _
      ((measurable_tailInverse M).pow_const 2).aestronglyMeasurable
    exact ae_of_all _ fun d ↦ ⟨sq_nonneg _, pow_le_pow_left₀
      (tailInverse_bounds hM d).1 (tailInverse_bounds hM d).2 2⟩
  have h4 : Integrable (fun d ↦ f d^4) (scaledDistanceLaw 2 1) := by
    have h := (memLp_two_iff_integrable_sq hf2.aestronglyMeasurable).mp hf2
    simpa only [← pow_mul] using h
  have h2 := (memLp_two_iff_integrable_sq hf.aestronglyMeasurable).mp hf
  have hd := truncatedDerivative_memLp hM
  rw [variance_eq_sub hd]
  apply (sub_le_self _ (sq_nonneg _)).trans
  calc
    _ ≤ ∫ d, 2*f d^4+2*f d^2 ∂scaledDistanceLaw 2 1 := by
      apply integral_mono_of_nonneg
      · exact ae_of_all _ fun _ ↦ sq_nonneg _
      · exact (h4.const_mul _).add (h2.const_mul _)
      · exact ae_of_all _ fun d ↦ by
          change (f d^2-f d)^2 ≤ 2*f d^4+2*f d^2
          nlinarith [sq_nonneg (f d^2+f d)]
    _ = _ := by
      rw [integral_add (h4.const_mul _) (h2.const_mul _),
        integral_const_mul, integral_const_mul,
        (critical_truncated_moments hM hM1).2.2, (critical_truncated_moments hM hM1).2.1]

theorem critical_derivative_variance_scale :
    Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(2*((criticalCutoff n)⁻¹^2-1) +
      2*(-2*Real.log (criticalCutoff n)))/(criticalRate n)^4) atTop (𝓝 0) := by
  have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
  have hn := tendsto_natCast_atTop_atTop (R := ℝ)
  have h₁ := ((tendsto_pow_atTop (show (3:ℕ) ≠ 0 by norm_num)).comp (Real.tendsto_sqrt_atTop.comp hlog)).inv_tendsto_atTop
  have h₂ := (hn.atTop_mul_atTop₀ ((tendsto_pow_atTop (show (2:ℕ) ≠ 0 by norm_num)).comp hlog)).inv_tendsto_atTop
  have h₃ := (hn.atTop_mul_atTop₀ hlog).inv_tendsto_atTop
  have h := (h₁.const_mul 2).sub (h₂.const_mul 2) |>.add
    ((criticalCutoff_log_ratio.mul h₃).const_mul 2)
  simp only [mul_zero,sub_zero,add_zero] at h
  refine h.congr' ?_
  filter_upwards [eventually_ge_atTop (2:ℕ)] with n hn2
  have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
  have hn0 : 0 < (n:ℝ) := by linarith
  have hl := Real.log_pos hn'
  have hs := Real.sqrt_pos.mpr hl
  have hsq : Real.sqrt (Real.log n)^2 = Real.log n := Real.sq_sqrt hl.le
  have hrate : criticalRate n ^ 4 = ((n:ℝ)*Real.log n)^2 := by
    rw [show (4:ℕ)=2*2 by norm_num,pow_mul]
    unfold criticalRate
    rw [Real.sq_sqrt (mul_nonneg hn0.le hl.le)]
  have hc : (criticalCutoff n)⁻¹^2 = (n:ℝ)*Real.sqrt (Real.log n) := by
    rw [criticalCutoff, ite_eq_left hn2, inv_inv, Real.sq_sqrt (mul_nonneg hn0.le hs.le)]
  simp only [Function.comp_apply, Pi.inv_apply, hc, hrate]
  generalize Real.sqrt (Real.log n) = q at *
  rw [← hsq]
  field_simp [hn0.ne',hs.ne']

/-- Concentration of the truncated empirical negative derivative normalized
by n log n. The mean and the variance bound are both explicit. -/
theorem critical_truncated_derivative_lln {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInMeasure P (fun n ω ↦ (∑ i : Fin n,
      truncatedDerivative (criticalCutoff n) (1-s.obs i ω))/(criticalRate n)^2)
      atTop (fun _ ↦ 1) := by
  let X (n i : ℕ) (ω : Ω) := (criticalRate n ^ 2)⁻¹ *
    truncatedDerivative (criticalCutoff n) (1-s.obs i ω)
  let W (n : ℕ) (ω : Ω) := ∑ i ∈ Finset.range n, X n i ω
  have hmf (n : ℕ) : Measurable (truncatedDerivative (criticalCutoff n)) :=
    ((measurable_tailInverse _).pow_const 2).sub (measurable_tailInverse _)
  have hX (n i : ℕ) : MemLp (X n i) 2 P :=
    ((powerBeta_distance_law s i).memLp_fun_comp
      (truncatedDerivative_memLp (criticalCutoff_pos n))).const_mul _
  have hind (n : ℕ) : iIndepFun (X n) P := by
    exact s.independent.comp
      (fun _ x ↦ (criticalRate n ^ 2)⁻¹*truncatedDerivative (criticalCutoff n) (1-x))
      (fun _ ↦ ((hmf n).comp (by fun_prop)).const_mul _)
  have hW (n : ℕ) : MemLp (W n) 2 P := by
    rw [show W n = ∑ i ∈ Finset.range n, X n i by funext ω; simp only [W,Finset.sum_apply]]
    exact memLp_finsetSum' (Finset.range n) (fun i _ ↦ hX n i)
  have hmean : Tendsto (fun n ↦ ∫ ω, W n ω ∂P) atTop (𝓝 1) := by
    have hlog := Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop
    have h := criticalCutoff_log_ratio.sub
      (criticalTruncatedMean_limit.mul hlog.inv_tendsto_atTop)
    simp only [mul_zero,sub_zero] at h
    refine h.congr' ?_
    filter_upwards [criticalCutoff_lt_one,eventually_ge_atTop (2:ℕ)] with n hn hn2
    have hn' : (1:ℝ) < n := by exact_mod_cast (show 1 < n by omega)
    have hn0 : 0 < (n:ℝ) := by linarith
    have hl := Real.log_pos hn'
    have hr : criticalRate n ^ 2 = (n:ℝ)*Real.log n :=
      Real.sq_sqrt (mul_nonneg hn0.le hl.le)
    have he (i : ℕ) : (∫ ω, X n i ω ∂P) =
        (criticalRate n ^ 2)⁻¹ * (-2*Real.log (criticalCutoff n)-2*(1-criticalCutoff n)) := by
      unfold X
      rw [integral_const_mul]
      congr 1
      exact ((powerBeta_distance_law s i).integral_comp (hmf n).aestronglyMeasurable).trans
        (truncatedDerivative_mean (criticalCutoff_pos n) hn.le)
    unfold W
    rw [integral_finsetSum _ (fun i _ ↦ (hX n i).integrable one_le_two)]
    simp_rw [he, Finset.sum_const, Finset.card_range, nsmul_eq_mul, hr]
    simp only [criticalTruncatedMean, Pi.inv_apply, Function.comp_apply]
    rw [(critical_truncated_moments (criticalCutoff_pos n) hn.le).1]
    field_simp [hn0.ne',hl.ne']
  have hvar : Tendsto (fun n ↦ Var[W n; P]) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      critical_derivative_variance_scale
    · exact Filter.Eventually.of_forall fun n ↦ variance_nonneg _ _
    · filter_upwards [criticalCutoff_lt_one] with n hn
      rw [show W n = ∑ i ∈ Finset.range n, X n i by funext ω; simp only [W,Finset.sum_apply]]
      rw [IndepFun.variance_sum (fun i _ ↦ hX n i) (fun i _ j _ hij ↦ (hind n).indepFun hij)]
      have he (i : ℕ) : Var[X n i; P] ≤
          ((criticalRate n ^ 2)⁻¹)^2 * (2*((criticalCutoff n)⁻¹^2-1)+
            2*(-2*Real.log (criticalCutoff n))) := by
        unfold X
        rw [variance_const_mul]
        apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
        have hlaw := powerBeta_distance_law s i
        have heq : Var[truncatedDerivative (criticalCutoff n); scaledDistanceLaw 2 1] =
            Var[fun ω ↦ truncatedDerivative (criticalCutoff n) (1-s.obs i ω); P] := by
          rw [← hlaw.map_eq, variance_map (hmf n).aemeasurable hlaw.aemeasurable]
          rfl
        rw [← heq]
        exact truncatedDerivative_variance_bound (criticalCutoff_pos n) hn.le
      calc
        _ ≤ ∑ i ∈ Finset.range n, ((criticalRate n ^ 2)⁻¹)^2 *
            (2*((criticalCutoff n)⁻¹^2-1)+2*(-2*Real.log (criticalCutoff n))) :=
          Finset.sum_le_sum fun i _ ↦ he i
        _ = _ := by
          rw [Finset.sum_const, Finset.card_range, nsmul_eq_mul, inv_pow, ← pow_mul]
          norm_num
          ring
  have hconv : TendstoInMeasure P W atTop (fun _ ↦ 1) := by
    rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have hv := hvar.div_const ((ε/2)^2)
    rw [zero_div] at hv
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hv
    · exact Filter.Eventually.of_forall fun _ ↦ measureReal_nonneg
    · filter_upwards [(Metric.tendsto_nhds.mp hmean) (ε/2) (by linarith)] with n hn
      have hn' : |(∫ ω, W n ω ∂P)-1| < ε/2 := by simpa only [Real.dist_eq] using hn
      apply le_trans (measureReal_mono (show {ω | ε ≤ ‖W n ω-1‖} ⊆
          {ω | ε/2 ≤ |W n ω-(∫ ω, W n ω ∂P)|} from ?_))
        (by
          have hh := meas_ge_le_variance_div_sq (hW n) (show 0 < ε/2 by linarith)
          exact (ENNReal.toReal_mono ENNReal.ofReal_lt_top.ne hh).trans_eq
            (ENNReal.toReal_ofReal (div_nonneg (variance_nonneg _ _) (sq_nonneg _))))
      intro ω hω
      change ε ≤ ‖W n ω-1‖ at hω
      rw [Real.norm_eq_abs] at hω
      have hh := abs_add_le (W n ω-(∫ ω, W n ω ∂P)) ((∫ ω, W n ω ∂P)-1)
      rw [sub_add_sub_cancel] at hh
      change ε/2 ≤ |W n ω-(∫ ω, W n ω ∂P)|
      linarith
  apply hconv.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  unfold W X
  rw [← Finset.mul_sum, Fin.sum_univ_eq_sum_range
      (fun i ↦ truncatedDerivative (criticalCutoff n) (1-s.obs i ω))]
  ring

/-- Removing the cutoff in the empirical derivative costs a vanishing
probability, even though its untruncated expectation is infinite. -/
theorem critical_derivative_lln {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (powerBetaLaw 2)) :
    TendstoInMeasure P (fun n ω ↦ (∑ i : Fin n,
      s.obs i ω/(1-s.obs i ω)^2)/(criticalRate n)^2)
      atTop (fun _ ↦ 1) := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro ε hε
  let E (n : ℕ) := {ω | ε ≤ ‖(∑ i : Fin n,
      truncatedDerivative (criticalCutoff n) (1-s.obs i ω))/(criticalRate n)^2-1‖}
  let F (n : ℕ) := {ω | ∃ i : Fin n, 1-s.obs i ω ≤ criticalCutoff n}
  have hE := (tendstoInMeasure_iff_measureReal_norm.mp
    (critical_truncated_derivative_lln s) ε hε)
  have hF := critical_cutoff_failure s
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa only [add_zero] using hE.add hF)
  · exact Filter.Eventually.of_forall fun _ ↦ measureReal_nonneg
  · exact Filter.Eventually.of_forall fun n ↦ by
      apply le_trans (measureReal_mono (show {ω | ε ≤ ‖(∑ i : Fin n,
        s.obs i ω/(1-s.obs i ω)^2)/(criticalRate n)^2-1‖} ⊆ E n ∪ F n from ?_))
        (measureReal_union_le _ _)
      intro ω hω
      by_cases hf : ω ∈ F n
      · exact Or.inr hf
      · apply Or.inl
        have hc (i : Fin n) : criticalCutoff n < 1-s.obs i ω := by
          exact lt_of_not_ge (fun h ↦ hf ⟨i,h⟩)
        have he (i : Fin n) : truncatedDerivative (criticalCutoff n) (1-s.obs i ω) =
            s.obs i ω/(1-s.obs i ω)^2 := by
          have ht := criticalCutoff_pos n
          unfold truncatedDerivative
          rw [tailInverse, indicator_of_mem (show 1-s.obs i ω ∈ Ioi (criticalCutoff n) from hc i)]
          field_simp [(ht.trans (hc i)).ne']
          ring
        change ε ≤ ‖(∑ i : Fin n, truncatedDerivative (criticalCutoff n)
          (1-s.obs i ω))/(criticalRate n)^2-1‖
        simp only [he]
        exact hω

/-- The critical local drift is minus v after normalization. -/
theorem critical_local_drift {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] (s : IIDSample P (powerBetaLaw 2)) (v : ℝ) :
    TendstoInMeasure P (fun n ω ↦ v +
      (endpointScore 2 (fun i : Fin n ↦ s.obs i ω) (1+v/criticalRate n) -
        endpointScore 2 (fun i : Fin n ↦ s.obs i ω) 1) /
      criticalRate n) atTop 0 := by
  have h := local_drift_of_derivative_lln (by norm_num : (1:ℝ)<2) s v criticalRate
    (criticalRate_atTop.eventually (eventually_gt_atTop 0)) 1 (by norm_num)
    (by simpa only [show (2:ℝ)-1=1 by norm_num, one_mul] using critical_derivative_lln s)
    (critical_feasibility s)
  simpa only [one_mul] using h

/-- Regular crossing convergence, using the local drift lemma. -/
theorem regular_crossing_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (v : ℝ) :
    Tendsto (fun n ↦ P.real (gaussianCrossing s regularRate n v)) atTop
      (𝓝 ((gaussianReal 0 (Real.toNNReal ((α-2)/α))).real (Ioi v))) := by
  let I := α/(α-2)
  have hI : 0 < I := div_pos (by linarith) (by linarith)
  apply gaussian_crossing_of_score s regularRate v (fun n ↦ I*regularRate n) _ _ _
    _ (regular_feasibility hα s v)
  · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact mul_pos hI (Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn))
  · exact ne_of_gt (Real.toNNReal_pos.mpr (div_pos (by linarith) (by linarith)))
  · apply tendstoInDistribution_of_tendstoInMeasure_sub
      _ _ (regular_truth_endpoint_clt hα s)
    · convert regular_local_drift hα s v using 2
      funext ω
      simp only [Pi.sub_apply]
      unfold I
      ring
    · intro n
      unfold endpointScore
      have hm (i : Fin n) := (s.law i).aemeasurable
      fun_prop

/-- Critical crossing convergence, using the critical score CLT and local drift. -/
theorem critical_crossing_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (powerBetaLaw 2)) (v : ℝ) :
    Tendsto (fun n ↦ P.real (gaussianCrossing s criticalRate n v)) atTop
      (𝓝 ((gaussianReal 0 1).real (Ioi v))) := by
  apply gaussian_crossing_of_score s criticalRate v criticalRate _ _ (by norm_num)
    _ (critical_feasibility s v)
  · exact criticalRate_atTop.eventually (eventually_gt_atTop 0)
  · apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ (critical_truth_score_clt s)
    · convert critical_local_drift s v using 2
      funext ω
      simp only [Pi.sub_apply]
      ring
    · intro n
      unfold endpointScore
      have hm (i : Fin n) := (s.law i).aemeasurable
      fun_prop

/-- Regular global MLE limit. -/
theorem powerBeta_regular_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {α : ℝ} (hα : 2 < α)
    (s : IIDSample P (powerBetaLaw α)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood α (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    TendstoInDistribution (fun n ω ↦ regularRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (Real.toNNReal ((α-2)/α))) := by
  apply gaussian_limit_of_crossings (by linarith) s B hB regularRate _ _ (regular_crossing_limit hα s)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  exact Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)

/-- Critical global MLE limit. -/
theorem powerBeta_critical_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (powerBetaLaw 2)) (B : EstimatorSequence Ω ℝ)
    (hB : ∀ n > 0, ∀ᵐ ω ∂P,
      IsMaxOn (likelihood 2 (fun i : Fin n ↦ s.obs i ω)) univ (B.estimate n ω)) :
    TendstoInDistribution (fun n ω ↦ criticalRate n * (B.estimate n ω - 1))
      atTop id (fun _ ↦ P) (gaussianReal 0 1) := by
  apply gaussian_limit_of_crossings (by norm_num) s B hB criticalRate _ _ (critical_crossing_limit s)
  filter_upwards [eventually_gt_atTop (1 : ℕ)] with n hn
  have hn' : (1 : ℝ) < n := by exact_mod_cast hn
  exact Real.sqrt_pos.mpr (mul_pos (by linarith) (Real.log_pos hn'))


end Asymptotics.Endpoint

end
