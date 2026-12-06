module

public import Asymptotics.Threshold.Joint
public import Asymptotics.Basic.Limit
import Asymptotics.Reparam.Delta
import Asymptotics.ExpFamily.Families.Exp
import all Asymptotics.ExpFamily.Families.Exp
import Mathlib.Analysis.Calculus.Deriv.Slope
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Free-endpoint shape on the exponential scale -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

/-- The right CDF slope after a differentiable change of scale. -/
theorem exp_cdf_slope {a k : ℝ} (ha : 0 < a) {g : ℝ → ℝ} (hg : g 0 = 0)
    (hd : HasDerivAt g k 0) (hpos : ∀ᶠ s in 𝓝[>] (0 : ℝ), 0 ≤ g s) :
    Tendsto (fun s ↦ cdf (expMeasure a) (g s) / s) (𝓝[>] 0) (𝓝 (a * k)) := by
  have hderiv : HasDerivAt (fun s ↦ 1 - Real.exp (-(a * g s))) (a * k) 0 := by
    simpa [hg, mul_comm] using (((hd.const_mul a).neg.exp).const_sub (1 : ℝ))
  apply hderiv.tendsto_slope_zero_right.congr'
  filter_upwards [hpos] with s hs
  simp [cdf_expMeasure_eq ha, hs, hg, div_eq_inv_mul, smul_eq_mul]

/-- The exponential moments needed for the shape CLT, from the log partition. -/
theorem exponential_moments {a : ℝ} (ha : 0 < a) :
    MemLp (id : ℝ → ℝ) 2 (expMeasure a) ∧
    (∫ x, x ∂expMeasure a) = a⁻¹ ∧
    Var[id; expMeasure a] = (a ^ 2)⁻¹ := by
  let V := EuclideanSpace ℝ (Fin 1)
  let p : V := WithLp.toLp 2 (fun _ ↦ a)
  let v : V := WithLp.toLp 2 (fun _ ↦ -1)
  have hp : p ∈ ExpFamily.Exp.domain := ha
  have h := ExpFamily.Exp.model.directional_partition_moments hp v
  have hproj : ExpFamily.Exp.model.projection v = id := by
    ext x
    change ⟪ExpFamily.Exp.statistic x, v⟫ = x
    rw [ExpFamily.Exp.statistic_inner]
    change -((-1 : ℝ) * x) = x
    ring
  have hpart : (fun t : ℝ ↦ ExpFamily.Exp.model.partition (p + t • v)) =
      fun t ↦ -Real.log (a - t) := by
    ext t
    change -Real.log (a + t * (-1)) = -Real.log (a - t)
    congr 2
    ring
  rw [ExpFamily.Exp.law_eq hp, hproj, hpart] at h
  change MemLp id 2 (expMeasure a) ∧ deriv _ _ = _ ∧ iteratedDeriv _ _ _ = _ at h
  have hd (t : ℝ) (ht : a - t ≠ 0) :
      HasDerivAt (fun t : ℝ ↦ -Real.log (a - t)) (a - t)⁻¹ t := by
    simpa [Pi.neg_def, div_eq_mul_inv] using
      ((((hasDerivAt_id t).const_sub a).log ht).neg)
  refine ⟨h.1, h.2.1.symm.trans ?_, h.2.2.symm.trans ?_⟩
  · simpa using (hd 0 (by simpa using ha.ne')).deriv
  · have he : deriv (fun t : ℝ ↦ -Real.log (a - t)) =ᶠ[𝓝 0] fun t ↦ (a - t)⁻¹ := by
      have hc : ∀ᶠ t : ℝ in 𝓝 0, a - t ≠ 0 :=
        (show ContinuousAt (fun t : ℝ ↦ a - t) 0 by fun_prop).eventually_ne (by simpa using ha.ne')
      exact hc.mono fun t ht ↦ (hd t ht).deriv
    rw [iteratedDeriv_succ, iteratedDeriv_one, he.deriv_eq]
    have hd' : HasDerivAt (fun t : ℝ ↦ (a - t)⁻¹) (a ^ 2)⁻¹ 0 := by
      simpa [Pi.inv_def] using (((hasDerivAt_id (0 : ℝ)).const_sub a).inv
        (by simpa using ha.ne'))
    exact hd'.deriv

/-- The exponential sample mean obeys the scalar CLT in rate coordinates. -/
theorem exponential_mean_limit {a : ℝ} (ha : 0 < a)
    (sample : IIDSample P (expMeasure a)) :
    TendstoInDistribution (rootNError (empiricalMean sample id) a⁻¹) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((a ^ 2)⁻¹ : ℝ).toNNReal) := by
  let := isProbabilityMeasure_expMeasure ha
  obtain ⟨hLp, hm, hv⟩ := exponential_moments ha
  have h := sample.law 0
  have hm' : (∫ ω, sample.obs 0 ω ∂P) = a⁻¹ := by rwa [h.integral_eq]
  have hv' : Var[sample.obs 0; P] = (a ^ 2)⁻¹ := by
    rw [← variance_id_map h.aemeasurable, h.map_eq, hv]
  have hg : HasLaw (id : ℝ → ℝ) (gaussianReal 0 Var[sample.obs 0; P].toNNReal)
      (gaussianReal 0 ((a ^ 2)⁻¹ : ℝ).toNNReal) := ⟨measurable_id.aemeasurable, by simp [hv']⟩
  have hLp' : MemLp (sample.obs 0) 2 P := h.memLp hLp
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hg hLp' sample.independent
    (fun i ↦ sample.identDistrib i 0)
  rw [hm'] at hc
  have he : (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹ *
      (∑ k ∈ Finset.range n, sample.obs k ω - (n : ℝ) * a⁻¹)) =
      rootNError (empiricalMean sample id) a⁻¹ := by
    ext n ω
    by_cases hn : n = 0
    · simp [hn, rootNError]
    · have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
      have hs := Real.sqrt_pos.mpr hn'
      have hsq := Real.sq_sqrt hn'.le
      simp only [rootNError, empiricalMean, smul_eq_mul, id_eq]
      field_simp
      rw [hsq]
  rwa [he] at hc


/-- On the sample-size scale the exponential sample minimum has its original rate. -/
theorem exponential_min_limit {a : ℝ} (ha : 0 < a) (sample : IIDSample P (expMeasure a)) :
    let := isProbabilityMeasure_expMeasure ha
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * sampleMin sample n ω)
      atTop id (fun _ ↦ P) (expMeasure a) := by
  let := isProbabilityMeasure_expMeasure ha
  have hs := exp_cdf_slope ha (g := id) rfl (hasDerivAt_id 0)
    (show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 ≤ id s from
      (show ∀ᶠ s : ℝ in 𝓝[>] 0, s ∈ Ioi (0 : ℝ) from self_mem_nhdsWithin).mono
        fun s h ↦ (show (0 : ℝ) < s from h).le)
  simpa using lower_endpoint_limit sample ha (θ := 0) (by simpa using hs)

private theorem sqrt_min_vanishes {a : ℝ} (ha : 0 < a) (sample : IIDSample P (expMeasure a)) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ Real.sqrt n * sampleMin sample n ω) atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure ha
  have htight := boundedInProbability_of_limit (exponential_min_limit ha sample)
  rw [tendstoInMeasure_iff_norm]
  intro ε he
  refine tendsto_order.2 ⟨fun y hy ↦ Eventually.of_forall fun _ ↦ hy.trans_le bot_le, ?_⟩
  intro η hη
  obtain ⟨R, _, hR⟩ := htight η hη
  have hs : Tendsto (fun n : ℕ ↦ Real.sqrt n) atTop atTop :=
    Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hR, hs.eventually (eventually_gt_atTop (R / ε))] with n hn hns
  refine (measure_mono ?_).trans_lt hn
  intro ω hω
  change ε ≤ ‖Real.sqrt n * sampleMin sample n ω - 0‖ at hω
  change R < ‖(n : ℝ) * sampleMin sample n ω‖
  rw [sub_zero] at hω
  have hh : (n : ℝ) * sampleMin sample n ω =
      Real.sqrt n * (Real.sqrt n * sampleMin sample n ω) := by
    rw [← mul_assoc, ← pow_two, Real.sq_sqrt (Nat.cast_nonneg _)]
  rw [hh, norm_mul, Real.norm_of_nonneg (Real.sqrt_nonneg _)]
  exact ((div_lt_iff₀ he).mp hns).trans_le (mul_le_mul_of_nonneg_left hω (Real.sqrt_nonneg _))

/-- Mean excess over the sample minimum on the exponential log-ratio scale. -/
@[expose] noncomputable def exponentialGapMean {a : ℝ} (sample : IIDSample P (expMeasure a))
    (n : ℕ) (ω : Ω) : ℝ :=
  empiricalMean sample id n ω - sampleMin sample n ω

/-- The sample minimum has no first-order effect on the CLT for mean log excess. -/
theorem exponential_gap_mean_limit {a : ℝ} (ha : 0 < a) (sample : IIDSample P (expMeasure a)) :
    TendstoInDistribution (rootNError (exponentialGapMean sample) a⁻¹)
      atTop id (fun _ ↦ P) (gaussianReal 0 ((a ^ 2)⁻¹ : ℝ).toNNReal) := by
  have hm := exponential_mean_limit ha sample
  apply limit_of_sub_tendstoInMeasure hm
  · intro n
    exact (((Finset.aemeasurable_fun_sum _ fun i _ ↦ (sample.law i).aemeasurable).const_mul
      (n : ℝ)⁻¹).sub (aemeasurable_sampleMin sample n) |>.sub_const a⁻¹).const_mul _
  · have h := sqrt_min_vanishes ha sample
    have hn : TendstoInMeasure P (fun (n : ℕ) ω ↦ -(Real.sqrt n * sampleMin sample n ω))
        atTop (fun _ ↦ 0) := by
      simpa only [tendstoInMeasure_iff_norm, sub_zero, norm_neg] using h
    apply hn.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all P fun _ ↦ rfl)
    simp only [rootNError, exponentialGapMean, smul_eq_mul]
    ring


/-- Closed-form free-endpoint shape, in exponential coordinates. -/
@[expose] noncomputable def exponentialShape {a : ℝ} (sample : IIDSample P (expMeasure a))
    (n : ℕ) (ω : Ω) : ℝ := (exponentialGapMean sample n ω)⁻¹

/-- The shape estimator in either log-ratio model has a Gaussian marginal limit. -/
theorem exponential_shape_limit {a : ℝ} (ha : 0 < a) (sample : IIDSample P (expMeasure a)) :
    TendstoInDistribution (rootNError (exponentialShape sample) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a ^ 2).toNNReal) := by
  let μ := gaussianReal 0 ((a ^ 2)⁻¹ : ℝ).toNNReal
  let Q := gaussianReal 0 (a ^ 2).toNNReal
  have h := exponential_gap_mean_limit ha sample
  have hg (n : ℕ) : AEMeasurable (exponentialGapMean sample n) P :=
    ((Finset.aemeasurable_fun_sum _ fun i _ ↦ (sample.law i).aemeasurable).const_mul
      (n : ℝ)⁻¹).sub (aemeasurable_sampleMin sample n)
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hg n).mk _, fun n ↦ (hg n).measurable_mk⟩
  have hm : TendstoInDistribution (rootNError m.estimate a⁻¹) atTop id (fun _ ↦ P) μ := by
    refine h.congr (fun n ↦ ?_) (ae_of_all μ fun _ ↦ rfl)
    filter_upwards [(hg n).ae_eq_mk] with ω hw
    simp only [rootNError, m, hw]
  have hderiv := (hasDerivAt_id a⁻¹).inv (inv_ne_zero ha.ne')
  have hd := Reparam.delta_method hderiv.hasFDerivAt measurable_inv hm
  have he (x : ℝ) : (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) x = -(a ^ 2) * x := by
    simp [ContinuousLinearMap.smulRight_apply, inv_pow, div_eq_mul_inv, mul_comm]
  have hz : HasLaw (fun x : ℝ ↦ -(a ^ 2) * x) Q μ := by
    refine ⟨by fun_prop, ?_⟩
    dsimp [μ, Q]
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    have hpos : 0 ≤ (a ^ 2)⁻¹ := by positivity
    simp [Real.toNNReal_of_nonneg, hpos, sq_nonneg]
    field_simp
  refine ⟨fun n ↦ ((hg n).inv.sub_const a).const_mul _, measurable_id.aemeasurable, ?_⟩
  have htarget : μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) (id x)) = Q := by
    simp only [id_eq, he]
    exact hz.map_eq
  have htgt : (⟨μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) (id x)), inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨Q.map id, inferInstance⟩ := Subtype.ext (htarget.trans Measure.map_id.symm)
  have hd' := hd.tendsto
  change Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ m.estimate n)
    (a⁻¹)⁻¹ n), inferInstance⟩ : ProbabilityMeasure ℝ)) atTop
    (@nhds (ProbabilityMeasure ℝ) _ (⟨μ.map (fun x ↦
    (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (-(1 : ℝ) / (a⁻¹) ^ 2)) (id x)),
    inferInstance⟩ : ProbabilityMeasure ℝ)) at hd'
  have hd'' : Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ m.estimate n)
    (a⁻¹)⁻¹ n), inferInstance⟩ : ProbabilityMeasure ℝ)) atTop
      (@nhds (ProbabilityMeasure ℝ) _ ⟨Q.map id, inferInstance⟩) :=
    htgt ▸ hd'
  refine hd''.congr fun n ↦ Subtype.ext (Measure.map_congr ?_)
  filter_upwards [(hg n).ae_eq_mk] with ω hw
  simp [rootNError, exponentialShape, m, hw]


private theorem exp_restrict_shift {a z : ℝ} (ha : 0 < a) (hz : 0 ≤ z) :
    (expMeasure a).restrict (Ioi z) =
      ENNReal.ofReal (Real.exp (-(a * z))) • (expMeasure a).map (fun x ↦ z + x) := by
  let := isProbabilityMeasure_expMeasure ha
  have hmass (t : ℝ) : (expMeasure a) (Iic t) = ENNReal.ofReal (cdf (expMeasure a) t) :=
    (ofReal_cdf _ _).symm
  have htail (t : ℝ) (ht : 0 ≤ t) :
      (expMeasure a) (Ioi t) = ENNReal.ofReal (Real.exp (-(a * t))) := by
    rw [← ENNReal.ofReal_toReal (measure_ne_top _ _)]
    exact congrArg ENNReal.ofReal ((exp_tail ha t).trans (by simp [ht]))
  apply Measure.ext_of_Iic
  intro t
  rw [Measure.restrict_apply measurableSet_Iic, smul_apply, smul_eq_mul,
    Measure.map_apply (show Measurable (fun x : ℝ ↦ z + x) by fun_prop) measurableSet_Iic]
  have he : (fun x : ℝ ↦ z + x) ⁻¹' Iic t = Iic (t - z) := by
    ext x
    change z + x ≤ t ↔ x ≤ t - z
    rw [le_sub_iff_add_le, add_comm]
  rw [he, hmass, cdf_expMeasure_eq ha]
  by_cases ht : z < t
  · rw [ite_eq_left (sub_nonneg.mpr ht.le)]
    have hi : Iic t ∩ Ioi z = Ioi z \ Ioi t := by
      rw [sdiff_eq, compl_Ioi, inter_comm]
    rw [hi, measure_sdiff (Ioi_subset_Ioi ht.le) measurableSet_Ioi.nullMeasurableSet
      (measure_ne_top _ _), htail z hz, htail t (hz.trans ht.le),
      ← ENNReal.ofReal_mul (Real.exp_pos _).le,
      ← ENNReal.ofReal_sub _ (Real.exp_pos _).le, mul_sub, mul_one, ← Real.exp_add]
    have hx : -(a * z) + -(a * (t - z)) = -(a * t) := by ring
    rw [hx]
  · have ht' : t ≤ z := le_of_not_gt ht
    have hi : Iic t ∩ Ioi z = ∅ := by
      apply eq_empty_iff_forall_notMem.mpr
      exact fun x hx ↦ (not_lt_of_ge (hx.1.trans ht')) hx.2
    rw [hi, measure_empty]
    rcases ht'.eq_or_lt with rfl | hlt
    · simp
    · simp [not_le.mpr (sub_neg.mpr hlt)]

omit [IsProbabilityMeasure P] in
private theorem exponential_data_law {a : ℝ} (ha : 0 < a)
    (sample : IIDSample P (expMeasure a)) (n : ℕ) :
    P.map (fun ω (i : Fin n) ↦ sample.obs i ω) =
      Measure.pi (fun _ : Fin n ↦ expMeasure a) := by
  let := isProbabilityMeasure_expMeasure ha
  have hi := sample.independent.precomp (show Function.Injective (Fin.val : Fin n → ℕ) from
    Fin.val_injective)
  rw [hi.map_fun_eq_pi_map (fun i : Fin n ↦ (sample.law i.val).aemeasurable)]
  exact congrArg Measure.pi (funext fun i ↦ (sample.law i).map_eq)

private theorem exponential_data_restrict {a z : ℝ} (ha : 0 < a) (hz : 0 ≤ z) (n : ℕ) :
    (Measure.pi (fun _ : Fin n ↦ expMeasure a)).restrict (univ.pi (fun _ ↦ Ioi z)) =
      (ENNReal.ofReal (Real.exp (-(a * z)))) ^ n •
        (Measure.pi (fun _ : Fin n ↦ expMeasure a)).map (fun x i ↦ z + x i) := by
  let := isProbabilityMeasure_expMeasure ha
  rw [Measure.restrict_pi_pi]
  simp_rw [exp_restrict_shift ha hz]
  rw [Measure.pi_map_pi (f := fun _ x ↦ z + x)
    (fun _ ↦ (measurable_const.add measurable_id).aemeasurable)]
  let : ∀ _ : Fin n, IsFiniteMeasure
      (ENNReal.ofReal (Real.exp (-(a * z))) • (expMeasure a).map (fun x ↦ z + x)) :=
    fun _ ↦ Measure.smul_finite _ ENNReal.ofReal_ne_top
  apply Measure.pi_eq
  intro s hs
  rw [smul_apply, smul_eq_mul, Measure.pi_pi]
  simp only [smul_apply, smul_eq_mul, Finset.prod_mul_distrib, Finset.prod_const,
    Finset.card_univ, Fintype.card_fin]

private theorem sampleMin_shift {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (z : ℝ) :
    UnivariateML.Endpoint.sampleMin hn (fun i ↦ z + x i) =
      z + UnivariateML.Endpoint.sampleMin hn x := by
  refine eq_of_forall_lt_iff fun t ↦ ?_
  have h (y : Fin n → ℝ) (u : ℝ) :
      u < UnivariateML.Endpoint.sampleMin hn y ↔ ∀ i, u < y i := by
    simp [UnivariateML.Endpoint.sampleMin, Finset.lt_min'_iff]
  rw [h, ← sub_lt_iff_lt_add', h]
  constructor <;> intro H i <;> have hi := H i <;> linarith

omit [IsProbabilityMeasure P] in
private theorem aemeasurable_gap {a : ℝ} (sample : IIDSample P (expMeasure a)) (n : ℕ) :
    AEMeasurable (exponentialGapMean sample n) P :=
  ((Finset.aemeasurable_fun_sum _ fun i _ ↦ (sample.law i).aemeasurable).const_mul
    (n : ℝ)⁻¹).sub (aemeasurable_sampleMin sample n)

omit [IsProbabilityMeasure P] in
private theorem exponential_min_shape_tail_factor {a : ℝ} (ha : 0 < a)
    (sample : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0 < n) (z t : ℝ) :
    P.real {ω | z < sampleMin sample n ω ∧ t < rootNError (exponentialShape sample) a n ω} =
      P.real {ω | z < sampleMin sample n ω} *
        P.real {ω | t < rootNError (exponentialShape sample) a n ω} := by
  let := isProbabilityMeasure_expMeasure ha
  let D := fun ω (i : Fin n) ↦ sample.obs i ω
  let M := Measure.pi (fun _ : Fin n ↦ expMeasure a)
  let A : Set (Fin n → ℝ) := univ.pi (fun _ ↦ Ioi z)
  let K : (Fin n → ℝ) → ℝ := fun x ↦ Real.sqrt n *
    ((((n : ℝ)⁻¹ * ∑ i, x i) - UnivariateML.Endpoint.sampleMin hn x)⁻¹ - a)
  let B : Set (Fin n → ℝ) := K ⁻¹' Ioi t
  have hd : AEMeasurable D P := aemeasurable_pi_iff.mpr fun i ↦ (sample.law i).aemeasurable
  have hmap : P.map D = M := exponential_data_law ha sample n
  have hm : Measurable (UnivariateML.Endpoint.sampleMin hn : (Fin n → ℝ) → ℝ) := by
    apply measurable_of_Ioi
    intro v
    have he : (UnivariateML.Endpoint.sampleMin hn : (Fin n → ℝ) → ℝ) ⁻¹' Ioi v =
        univ.pi (fun _ ↦ Ioi v) := by
      ext x
      simp [UnivariateML.Endpoint.sampleMin, Finset.lt_min'_iff]
    rw [he]
    exact MeasurableSet.univ_pi (fun _ ↦ measurableSet_Ioi)
  have hK : Measurable K := by dsimp only [K]; fun_prop
  have hA : MeasurableSet A := MeasurableSet.univ_pi (fun _ ↦ measurableSet_Ioi)
  have hB : MeasurableSet B := hK measurableSet_Ioi
  have heA : D ⁻¹' A = {ω | z < sampleMin sample n ω} := by
    ext ω
    simp [D, A, lt_sampleMin_iff _ hn, Fin.forall_iff]
  have heB : D ⁻¹' B = {ω | t < rootNError (exponentialShape sample) a n ω} := by
    ext ω
    simp [D, B, K, rootNError, exponentialShape, exponentialGapMean, empiricalMean,
      Fin.sum_univ_eq_sum_range (fun i ↦ sample.obs i ω) n, sampleMin_eq_fin sample hn]
  have heAB : D ⁻¹' (A ∩ B) =
      {ω | z < sampleMin sample n ω ∧ t < rootNError (exponentialShape sample) a n ω} := by
    rw [preimage_inter, heA, heB]
    rfl
  have he (s : Set (Fin n → ℝ)) (hs : MeasurableSet s) : P.real (D ⁻¹' s) = M.real s :=
    congrArg ENNReal.toReal ((Measure.map_apply_of_aemeasurable hd hs).symm.trans
      (congrArg (fun μ : Measure (Fin n → ℝ) ↦ μ s) hmap))
  rw [← heAB, ← heA, ← heB, he _ (hA.inter hB), he _ hA, he _ hB]
  by_cases hz : 0 ≤ z
  · have hr : M.restrict A = (ENNReal.ofReal (Real.exp (-(a * z)))) ^ n •
        M.map (fun x i ↦ z + x i) := exponential_data_restrict ha hz n
    have hshift : (fun (x : Fin n → ℝ) i ↦ z + x i) ⁻¹' B = B := by
      ext x
      have he : K (fun i ↦ z + x i) = K x := by
        dsimp only [K]
        congr 3
        rw [sampleMin_shift hn, Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ,
          Fintype.card_fin, nsmul_eq_mul]
        have hn' : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr hn.ne'
        field_simp
        ring
      simp [B, he]
    have hRA : M.real A = (ENNReal.ofReal (Real.exp (-(a * z))) ^ n).toReal := by
      have h := congrArg (fun μ : Measure (Fin n → ℝ) ↦ μ univ) hr
      rw [Measure.restrict_apply_univ, smul_apply, Measure.map_apply (by fun_prop)
        MeasurableSet.univ, preimage_univ, measure_univ, smul_eq_mul, mul_one] at h
      exact congrArg ENNReal.toReal h
    have hRB := congrArg (fun μ : Measure (Fin n → ℝ) ↦ μ B) hr
    rw [Measure.restrict_apply hB, inter_comm B A, smul_apply, smul_eq_mul,
      Measure.map_apply (by fun_prop) hB, hshift] at hRB
    rw [measureReal_def, hRB, ENNReal.toReal_mul, ← hRA, ← measureReal_def]
  · have hz' : z < 0 := lt_of_not_ge hz
    have hA' : M A = 1 := by
      have hx : (expMeasure a) (Ioi z) = 1 := by
        rw [← ENNReal.ofReal_toReal (measure_ne_top _ _)]
        simp [← measureReal_def, exp_tail ha z, hz]
      simp [M, A, Measure.pi_pi, hx]
    have hAc : M Aᶜ = 0 := by
      rw [measure_compl hA (measure_ne_top _ _), hA', measure_univ, tsub_self]
    have hAE : A =ᵐ[M] univ := by
      have hmem : ∀ᵐ x ∂M, x ∈ A := by exact hAc
      filter_upwards [hmem] with x hx
      simp [hx]
    have hAB : A ∩ B =ᵐ[M] B := by
      filter_upwards [hAE] with x hx
      simpa using and_congr_left (fun _ ↦ hx)
    rw [measureReal_def, measure_congr hAB, ← measureReal_def, measureReal_def M A, hA']
    simp

theorem exp_nullSingleton {a : ℝ} : NullSingletonClass (expMeasure a) := by
  unfold expMeasure gammaMeasure
  infer_instance

/-- The sample minimum of exponentials is independent of the free-endpoint shape. -/
theorem exponential_indep_min_shape {a : ℝ} (ha : 0 < a)
    (sample : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0 < n) :
    sampleMin sample n ⟂ᵢ[P] rootNError (exponentialShape sample) a n := by
  let Y := sampleMin sample n
  let Z := rootNError (exponentialShape sample) a n
  have hY : AEMeasurable Y P := aemeasurable_sampleMin sample n
  have hZ : AEMeasurable Z P := ((aemeasurable_gap sample n).inv.sub_const a).const_mul _
  let Q := (P.map Y).prod (P.map Z)
  have h : TendstoInDistribution (fun _ : ℕ ↦ fun ω ↦ (Y ω, Z ω)) atTop id
      (fun _ ↦ P) Q := by
    apply distribution_of_joint_tails (fun _ ↦ hY.prodMk hZ)
    intro s t
    change Tendsto (fun _ : ℕ ↦ P.real {ω | s < Y ω ∧ t < Z ω}) atTop
      (𝓝 (((P.map Y).prod (P.map Z)).real (Ioi s ×ˢ Ioi t)))
    rw [measureReal_prod_prod]
    have hy := congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable hY
      (measurableSet_Ioi (a := s)))
    have hz := congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable hZ
      (measurableSet_Ioi (a := t)))
    rw [show (P.map Y).real (Ioi s) = P.real {ω | s < Y ω} from hy,
      show (P.map Z).real (Ioi t) = P.real {ω | t < Z ω} from hz]
    exact (exponential_min_shape_tail_factor ha sample hn s t).symm ▸ tendsto_const_nhds
  apply (indepFun_iff_map_prod_eq_prod_map_map hY hZ).mpr
  let p : ProbabilityMeasure (ℝ × ℝ) := ⟨P.map (fun ω ↦ (Y ω, Z ω)), inferInstance⟩
  let q : ProbabilityMeasure (ℝ × ℝ) := ⟨Q.map id, inferInstance⟩
  have hp : Tendsto (fun _ : ℕ ↦ p) atTop (@nhds (ProbabilityMeasure (ℝ × ℝ)) _ p) :=
    tendsto_const_nhds
  have he : p = q := tendsto_nhds_unique hp h.tendsto
  exact (congrArg (fun p : ProbabilityMeasure (ℝ × ℝ) ↦ (p : Measure (ℝ × ℝ))) he).trans
    Measure.map_id

end Asymptotics.Threshold

end
