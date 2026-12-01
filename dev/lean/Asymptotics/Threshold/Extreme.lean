module

public import Asymptotics.Basic.Model
public import Mathlib.Probability.Distributions.Exponential
public import UnivariateML.Family.Endpoint
import Mathlib.Analysis.SpecialFunctions.Complex.LogBounds
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.MeasureTheory.Measure.Portmanteau

set_option linter.style.header false

/-! # Extreme-value limits at a moving endpoint -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Finite-sample probability that every observation belongs to the same set. -/
theorem all_mem_prob (sample : IIDSample P ν) (n : ℕ) {s : Set ℝ}
    (hs : MeasurableSet s) :
    P.real {ω | ∀ i < n, sample.obs i ω ∈ s} = (ν.real s) ^ n := by
  have he : {ω | ∀ i < n, sample.obs i ω ∈ s} =
      ⋂ i ∈ Finset.range n, sample.obs i ⁻¹' s := by
    ext ω
    simp
  have happ (i : ℕ) : P (sample.obs i ⁻¹' s) = ν s := by
    exact (Measure.map_apply_of_aemeasurable (sample.law i).aemeasurable hs).symm.trans
      (congrArg (fun μ : Measure ℝ ↦ μ s) (sample.law i).map_eq)
  rw [he, measureReal_def, sample.independent.meas_biInter
    (fun i _ ↦ ⟨s, hs, rfl⟩)]
  simp [happ, measureReal_def]

/-- Minimum of the first `n` observations, with observation zero used at sample size zero. -/
@[expose] noncomputable def sampleMin (sample : IIDSample P ν) (n : ℕ) (ω : Ω) : ℝ :=
  if h : (Finset.range n).Nonempty then (Finset.range n).inf' h (fun i ↦ sample.obs i ω)
  else sample.obs 0 ω

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem aemeasurable_sampleMin (sample : IIDSample P ν) (n : ℕ) :
    AEMeasurable (sampleMin sample n) P := by
  unfold sampleMin
  split
  · rename_i h
    let fm (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
    refine ⟨fun ω ↦ (Finset.range n).inf' h (fun i ↦ fm i ω), ?_, ?_⟩
    · apply measurable_of_Ioi
      intro x
      have he : (fun ω ↦ (Finset.range n).inf' h (fun i ↦ fm i ω)) ⁻¹' Ioi x =
          ⋂ i ∈ Finset.range n, fm i ⁻¹' Ioi x := by
        ext ω
        simp [Finset.lt_inf'_iff]
      rw [he]
      exact Finset.measurableSet_biInter _ fun i _ ↦
        (sample.law i).aemeasurable.measurable_mk measurableSet_Ioi
    · filter_upwards [ae_all_iff.mpr (fun i ↦ (sample.law i).aemeasurable.ae_eq_mk)] with ω hw
      simp only [hw, fm]
  · exact (sample.law 0).aemeasurable

omit [IsProbabilityMeasure P] in
/-- Strict upper tail of the centered minimum on any positive scale. -/
theorem sampleMin_tail (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    {r : ℝ} (hr : 0 < r) (θ t : ℝ) :
    P.real {ω | t < r * (sampleMin sample n ω - θ)} =
      (1 - cdf ν (θ + t / r)) ^ n := by
  have he : {ω | t < r * (sampleMin sample n ω - θ)} =
      {ω | ∀ i < n, sample.obs i ω ∈ Ioi (θ + t / r)} := by
    ext ω
    simp only [mem_ofPred_eq, mem_Ioi, sampleMin,
      dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
    rw [← div_lt_iff₀' hr, lt_sub_iff_add_lt, Finset.lt_inf'_iff]
    simp [add_comm]
  rw [he, all_mem_prob sample n measurableSet_Ioi, ← compl_Iic,
    probReal_compl_eq_one_sub measurableSet_Iic, cdf_eq_real]

omit [IsProbabilityMeasure P] in
/-- If the nonnegative sample loss has asymptotic one-observation tail mass `k/n`
at a given threshold, its minimum has limiting survival probability `exp (-k)`. -/
theorem sampleMin_tail_limit (sample : IIDSample P ν) (θ t k : ℝ) {r : ℕ → ℝ}
    (hr : ∀ᶠ n in atTop, 0 < r n)
    (h : Tendsto (fun n : ℕ ↦ (n : ℝ) * cdf ν (θ + t / r n)) atTop (𝓝 k)) :
    Tendsto (fun n ↦ P.real {ω | t < r n * (sampleMin sample n ω - θ)})
      atTop (𝓝 (Real.exp (-k))) := by
  apply (Real.tendsto_one_add_pow_exp_of_tendsto
    (show Tendsto (fun n : ℕ ↦ (n : ℝ) * -cdf ν (θ + t / r n)) atTop (𝓝 (-k)) by
      simpa only [mul_neg] using h.neg)).congr'
  filter_upwards [hr, eventually_gt_atTop (0 : ℕ)] with n hr hn
  rw [sampleMin_tail sample hn hr, sub_eq_add_neg]

omit [IsProbabilityMeasure ν] in
/-- Convergence of all strict upper-tail probabilities implies weak convergence on the real line. -/
theorem distribution_of_tails {Q : Measure ℝ} [IsProbabilityMeasure Q]
    {Y : ℕ → Ω → ℝ} (hY : ∀ n, AEMeasurable (Y n) P)
    (h : ∀ t, Tendsto (fun n ↦ P.real (Y n ⁻¹' Ioi t)) atTop (𝓝 (Q.real (Ioi t)))) :
    TendstoInDistribution Y atTop id (fun _ ↦ P) Q := by
  refine ⟨hY, measurable_id.aemeasurable, ?_⟩
  let μ (n : ℕ) : ProbabilityMeasure ℝ := ⟨P.map (Y n), inferInstance⟩
  let q : ProbabilityMeasure ℝ := ⟨Q, inferInstance⟩
  have hq : (⟨Q.map id, inferInstance⟩ : ProbabilityMeasure ℝ) = q := Subtype.ext Measure.map_id
  rw [hq]
  change Tendsto μ atTop (𝓝 q)
  have htail (t : ℝ) :
      Tendsto (fun n ↦ (μ n : Measure ℝ).real (Ioi t)) atTop (𝓝 (Q.real (Ioi t))) := by
    convert h t using 1
    ext n
    exact congrArg ENNReal.toReal (Measure.map_apply_of_aemeasurable (hY n) measurableSet_Ioi)
  have hm (M : Measure ℝ) [IsProbabilityMeasure M] {a b : ℝ} (hab : a < b) :
      M.real (Ioc a b) = (M : Measure ℝ).real (Ioi a) - (M : Measure ℝ).real (Ioi b) := by
    rw [← Ioi_sdiff_Ioi, measureReal_sdiff (Ioi_subset_Ioi hab.le) measurableSet_Ioi]
  apply (isPiSystem_Ioc (id : ℝ → ℝ) id).tendsto_probabilityMeasure_of_tendsto_of_mem
  · rintro _ ⟨a, b, _, rfl⟩
    exact measurableSet_Ioc
  · intro u hu x hx
    obtain ⟨⟨a, b⟩, hab, hsub⟩ := (nhds_basis_Ioo x).mem_iff.mp (hu.mem_nhds hx)
    obtain ⟨c, hac, hcx⟩ := exists_between hab.1
    obtain ⟨d, hxd, hdb⟩ := exists_between hab.2
    exact ⟨Ioc c d, ⟨c, d, hcx.trans hxd, rfl⟩,
      mem_of_superset (Ioo_mem_nhds hcx hxd) Ioo_subset_Ioc_self,
      fun y hy ↦ hsub ⟨hac.trans hy.1, hy.2.trans_lt hdb⟩⟩
  · rintro _ ⟨a, b, hab, rfl⟩
    change a < b at hab
    change Tendsto (fun n ↦ μ n (Ioc a b)) atTop (𝓝 (q (Ioc a b)))
    have ht := (htail a).sub (htail b)
    change Tendsto (fun n ↦ (μ n : Measure ℝ).real (Ioi a) -
      (μ n : Measure ℝ).real (Ioi b)) atTop (𝓝 (Q.real (Ioi a) - Q.real (Ioi b))) at ht
    have he (M : ProbabilityMeasure ℝ) :
        ((M : Measure ℝ).real (Ioi a) - (M : Measure ℝ).real (Ioi b)).toNNReal = M (Ioc a b) := by
      rw [← hm (M : Measure ℝ) hab, ProbabilityMeasure.toNNReal_measureReal_eq_coeFn]
    have ht' := (continuous_real_toNNReal.continuousAt.tendsto.comp ht).congr (fun n ↦ he (μ n))
    change Tendsto (fun n ↦ μ n (Ioc a b)) atTop (𝓝
      (((q : Measure ℝ).real (Ioi a) - (q : Measure ℝ).real (Ioi b)).toNNReal)) at ht'
    rwa [he q] at ht'

/-- Exponential survival probability, including thresholds below the support. -/
theorem exp_tail {f : ℝ} (hf : 0 < f) (t : ℝ) :
    (expMeasure f).real (Ioi t) = if 0 ≤ t then Real.exp (-(f * t)) else 1 := by
  let := isProbabilityMeasure_expMeasure hf
  rw [← compl_Iic, probReal_compl_eq_one_sub measurableSet_Iic, ← cdf_eq_real, cdf_expMeasure_eq hf]
  split_ifs <;> ring

omit [IsProbabilityMeasure ν] in
private theorem cdf_at_endpoint {θ f : ℝ}
    (h : Tendsto (fun s : ℝ ↦ cdf ν (θ + s) / s) (𝓝[>] 0) (𝓝 f)) :
    cdf ν θ = 0 := by
  have hs : Tendsto (fun s : ℝ ↦ cdf ν (θ + s)) (𝓝[>] 0) (𝓝 0) := by
    have he := h.mul (tendsto_id.mono_left nhdsWithin_le_nhds)
    rw [mul_zero] at he
    refine he.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
    exact div_mul_cancel₀ _ (ne_of_gt hs)
  exact le_antisymm (ge_of_tendsto hs (by
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
    exact (monotone_cdf ν) (le_add_of_nonneg_right (le_of_lt hs)))) (cdf_nonneg _ _)

/-- A positive right-hand CDF slope gives an exponential limit on the sample-size scale.
The ratio hypothesis is the one-sided expansion with zero constant term. -/
theorem lower_endpoint_limit (sample : IIDSample P ν) {θ f : ℝ} (hf : 0 < f)
    (h : Tendsto (fun s : ℝ ↦ cdf ν (θ + s) / s) (𝓝[>] 0) (𝓝 f)) :
    let := isProbabilityMeasure_expMeasure hf
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (sampleMin sample n ω - θ))
      atTop id (fun _ ↦ P) (expMeasure f) := by
  let := isProbabilityMeasure_expMeasure hf
  apply distribution_of_tails (fun n ↦ ((aemeasurable_sampleMin sample n).sub_const θ).const_mul _)
  intro t
  change Tendsto (fun n : ℕ ↦ P.real {ω | t < (n : ℝ) * (sampleMin sample n ω - θ)})
    atTop (𝓝 ((expMeasure f).real (Ioi t)))
  rw [exp_tail hf]
  by_cases ht : 0 < t
  · rw [ite_eq_left ht.le]
    have hd : Tendsto (fun n : ℕ ↦ t / (n : ℝ)) atTop (𝓝[>] 0) := by
      refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
      · simpa [div_eq_mul_inv] using
          (tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).const_mul t
      · filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
        exact div_pos ht (Nat.cast_pos.mpr hn)
    apply sampleMin_tail_limit sample θ t (f * t) (r := fun n : ℕ ↦ (n : ℝ))
    · exact (eventually_gt_atTop (0 : ℕ)).mono fun n hn ↦ Nat.cast_pos.mpr hn
    refine ((h.comp hd).mul_const t).congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    dsimp only [Function.comp_apply]
    have hn' : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr hn.ne'
    field_simp
  · have htarget : (if 0 ≤ t then Real.exp (-(f * t)) else 1) = 1 := by
      rcases (not_lt.mp ht).eq_or_lt with rfl | hlt
      · simp
      · simp [not_le.mpr hlt]
    rw [htarget]
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
    rw [sampleMin_tail sample hn hn']
    have hz := cdf_at_endpoint h
    have hle := monotone_cdf ν (show θ + t / (n : ℝ) ≤ θ by
      linarith [div_nonpos_of_nonpos_of_nonneg (not_lt.mp ht) hn'.le])
    rw [hz] at hle
    rw [le_antisymm hle (cdf_nonneg _ _), sub_zero, one_pow]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Apply a fixed measurable transformation to every observation. -/
@[expose] noncomputable def mapSample (sample : IIDSample P ν) (g : ℝ → ℝ)
    (hg : Measurable g) : IIDSample P (ν.map g) where
  obs i := g ∘ sample.obs i
  independent := sample.independent.comp (fun _ ↦ g) (fun _ ↦ hg)
  law i := (show HasLaw g (ν.map g) ν from ⟨hg.aemeasurable, rfl⟩).comp (sample.law i)

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Reflected sample for an upper endpoint. -/
@[expose] noncomputable def reflectedSample (sample : IIDSample P ν) :
    IIDSample P (ν.map (fun x ↦ -x)) :=
  mapSample sample (fun x ↦ -x) measurable_neg

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
/-- Maximum defined by reflection, with the same zero-size convention as the minimum. -/
@[expose] noncomputable def sampleMax (sample : IIDSample P ν) (n : ℕ) (ω : Ω) : ℝ :=
  -sampleMin (reflectedSample sample) n ω

/-- The mirrored exponential limit. The left tail of the reflected law
can be expressed in the original coordinates as `ν [θ - s, ∞)`. -/
theorem upper_endpoint_limit (sample : IIDSample P ν) {θ f : ℝ} (hf : 0 < f)
    (h : Tendsto (fun s : ℝ ↦ ν.real (Ici (θ - s)) / s) (𝓝[>] 0) (𝓝 f)) :
    let := isProbabilityMeasure_expMeasure hf
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) * (θ - sampleMax sample n ω))
      atTop id (fun _ ↦ P) (expMeasure f) := by
  let := isProbabilityMeasure_expMeasure hf
  have hc (s : ℝ) : cdf (ν.map (fun x ↦ -x)) (-θ + s) = ν.real (Ici (θ - s)) := by
    rw [cdf_eq_real, measureReal_def, Measure.map_apply measurable_neg measurableSet_Iic]
    have he : (fun x : ℝ ↦ -x) ⁻¹' Iic (-θ + s) = Ici (θ - s) := by
      ext x
      change -x ≤ -θ + s ↔ θ - s ≤ x
      constructor <;> intro h <;> linarith
    rw [he, measureReal_def]
  simp_rw [← hc] at h
  refine (lower_endpoint_limit (reflectedSample sample) hf h).congr
    (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  unfold sampleMax
  ring


omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem lt_sampleMin_iff (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) (x : ℝ) :
    x < sampleMin sample n ω ↔ ∀ i < n, x < sample.obs i ω := by
  simp [sampleMin, hn.ne']

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem sampleMax_lt_iff (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) (x : ℝ) :
    sampleMax sample n ω < x ↔ ∀ i < n, sample.obs i ω < x := by
  rw [sampleMax, neg_lt, lt_sampleMin_iff _ hn]
  simp [reflectedSample, mapSample, neg_lt_neg_iff]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem sampleMin_eq_fin (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) :
    sampleMin sample n ω = UnivariateML.Endpoint.sampleMin hn (fun i ↦ sample.obs i ω) := by
  refine eq_of_forall_lt_iff fun t ↦ ?_
  rw [lt_sampleMin_iff _ hn]
  unfold UnivariateML.Endpoint.sampleMin
  simp [Finset.lt_min'_iff, Fin.forall_iff]

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem sampleMax_eq_fin (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω) :
    sampleMax sample n ω = UnivariateML.Endpoint.sampleMax hn (fun i ↦ sample.obs i ω) := by
  refine eq_of_forall_gt_iff fun t ↦ ?_
  rw [sampleMax_lt_iff _ hn]
  unfold UnivariateML.Endpoint.sampleMax
  simp [Finset.max'_lt_iff, Fin.forall_iff]

/-- Weibull extreme-value law with survival `exp (-c * t ^ α)` for `t ≥ 0`. -/
noncomputable def weibullExtremeLaw (c α : ℝ) : Measure ℝ :=
  (expMeasure c).map (fun x ↦ (max x 0) ^ α⁻¹)

theorem weibullExtremeLaw_probability {c α : ℝ} (hc : 0 < c) :
    IsProbabilityMeasure (weibullExtremeLaw c α) := by
  let := isProbabilityMeasure_expMeasure hc
  unfold weibullExtremeLaw
  infer_instance

theorem weibullExtremeLaw_tail {c α : ℝ} (hc : 0 < c) (hα : 0 < α) (t : ℝ) :
    (weibullExtremeLaw c α).real (Ioi t) =
      if 0 ≤ t then Real.exp (-(c * t ^ α)) else 1 := by
  let := isProbabilityMeasure_expMeasure hc
  have hm : Measurable (fun x : ℝ ↦ (max x 0) ^ α⁻¹) :=
    (continuous_id.max continuous_const).measurable.pow_const _
  rw [weibullExtremeLaw, measureReal_def, Measure.map_apply hm measurableSet_Ioi, ← measureReal_def]
  split_ifs with ht
  · have he : (fun x : ℝ ↦ (max x 0) ^ α⁻¹) ⁻¹' Ioi t = Ioi (t ^ α) := by
      ext x
      change t < (max x 0) ^ α⁻¹ ↔ t ^ α < x
      have hx : 0 ≤ max x 0 := le_max_right _ _
      have hr : ((max x 0) ^ α⁻¹) ^ α = max x 0 := by
        rw [← Real.rpow_mul hx, inv_mul_cancel₀ hα.ne', Real.rpow_one]
      rw [← Real.rpow_lt_rpow_iff ht (Real.rpow_nonneg hx _) hα, hr]
      simp [lt_max_iff, not_lt.mpr (Real.rpow_nonneg ht α)]
    rw [he, exp_tail hc, ite_eq_left (Real.rpow_nonneg ht α)]
  · have he : (fun x : ℝ ↦ (max x 0) ^ α⁻¹) ⁻¹' Ioi t = univ := by
      ext x
      simp only [mem_preimage, mem_Ioi, mem_univ, iff_true]
      exact (lt_of_not_ge ht).trans_le (Real.rpow_nonneg (le_max_right _ _) _)
    rw [he, probReal_univ]

/-- A one-sided CDF expansion of order `α` gives a Weibull limit for the sample extreme.
In particular, this applies to `1 < α < 2` on the scale `n ^ (1 / α)`. -/
theorem lower_endpoint_power_limit (sample : IIDSample P ν) {θ c α : ℝ}
    (hc : 0 < c) (hα : 0 < α)
    (h : Tendsto (fun s ↦ cdf ν (θ + s) / s ^ α) (𝓝[>] (0 : ℝ)) (𝓝 c)) :
    let := weibullExtremeLaw_probability (α := α) hc
    TendstoInDistribution (fun (n : ℕ) ω ↦ (n : ℝ) ^ α⁻¹ * (sampleMin sample n ω - θ))
      atTop id (fun _ ↦ P) (weibullExtremeLaw c α) := by
  let := weibullExtremeLaw_probability (α := α) hc
  apply distribution_of_tails (fun n ↦ ((aemeasurable_sampleMin sample n).sub_const θ).const_mul _)
  intro t
  change Tendsto (fun n : ℕ ↦ P.real {ω | t < (n : ℝ) ^ α⁻¹ * (sampleMin sample n ω - θ)})
    atTop (𝓝 ((weibullExtremeLaw c α).real (Ioi t)))
  rw [weibullExtremeLaw_tail hc hα]
  have hr : ∀ᶠ n : ℕ in atTop, 0 < (n : ℝ) ^ α⁻¹ :=
    (eventually_gt_atTop 0).mono fun n hn ↦ Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  by_cases ht : 0 < t
  · rw [ite_eq_left ht.le]
    have hd : Tendsto (fun n : ℕ ↦ t / (n : ℝ) ^ α⁻¹) atTop (𝓝[>] 0) := by
      refine tendsto_nhdsWithin_iff.mpr ⟨?_, hr.mono fun n hn ↦ div_pos ht hn⟩
      have hh := (tendsto_rpow_atTop (inv_pos.mpr hα)).comp tendsto_natCast_atTop_atTop
      simpa [div_eq_mul_inv] using hh.inv_tendsto_atTop.const_mul t
    apply sampleMin_tail_limit sample θ t (c * t ^ α) hr
    refine ((h.comp hd).mul_const (t ^ α)).congr' ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hn' : (0 : ℝ) < n := Nat.cast_pos.mpr hn
    dsimp only [Function.comp_apply]
    rw [Real.div_rpow ht.le (Real.rpow_nonneg hn'.le _), ← Real.rpow_mul hn'.le,
      inv_mul_cancel₀ hα.ne', Real.rpow_one]
    have htn : t ^ α ≠ 0 := (Real.rpow_pos_of_pos ht _).ne'
    field_simp
  · have hz : cdf ν θ = 0 := by
      have hh : Tendsto (fun s : ℝ ↦ s ^ α) (𝓝[>] 0) (𝓝 0) := by
        have hh : Tendsto (fun s : ℝ ↦ s ^ α) (𝓝[>] 0) (𝓝 (0 ^ α)) :=
          (Real.continuousAt_rpow_const 0 α
          (Or.inr hα.le)).tendsto.mono_left nhdsWithin_le_nhds
        rwa [Real.zero_rpow hα.ne'] at hh
      have hs : Tendsto (fun s : ℝ ↦ cdf ν (θ + s)) (𝓝[>] 0) (𝓝 0) := by
        have he := h.mul hh
        rw [mul_zero] at he
        refine he.congr' ?_
        filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
        exact div_mul_cancel₀ _ (Real.rpow_pos_of_pos hs _).ne'
      exact le_antisymm (ge_of_tendsto hs (by
        filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with s hs
        exact (monotone_cdf ν) (le_add_of_nonneg_right (le_of_lt hs)))) (cdf_nonneg _ _)
    have htarget : (if 0 ≤ t then Real.exp (-(c * t ^ α)) else 1) = 1 := by
      rcases (not_lt.mp ht).eq_or_lt with rfl | hlt
      · simp [Real.zero_rpow hα.ne']
      · simp [not_le.mpr hlt]
    rw [htarget]
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ), hr] with n hn hr
    rw [sampleMin_tail sample hn hr]
    have hle := monotone_cdf ν (show θ + t / (n : ℝ) ^ α⁻¹ ≤ θ by
      linarith [div_nonpos_of_nonpos_of_nonneg (not_lt.mp ht) hr.le])
    rw [hz] at hle
    rw [le_antisymm hle (cdf_nonneg _ _), sub_zero, one_pow]

omit [IsProbabilityMeasure ν] in
/-- A sample from a real law without atoms is almost surely nonconstant from size two on. -/
theorem ae_nonconstant [NullSingletonClass ν] (s : IIDSample P ν) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∃ i j : Fin n, s.obs i ω ≠ s.obs j ω := by
  let D := {p : ℝ × ℝ | p.1 = p.2}
  have hD : MeasurableSet D := (isClosed_eq continuous_fst continuous_snd).measurableSet
  have hnull : (ν.prod ν) D = 0 := by
    apply Measure.measure_prod_null_of_ae_null hD
    apply ae_of_all
    intro x
    have he : Prod.mk x ⁻¹' D = {x} := by ext y; simp [D, eq_comm]
    change ν (Prod.mk x ⁻¹' D) = 0
    rw [he, measure_singleton]
  have hi := (s.independent.indepFun (show (0 : ℕ) ≠ 1 by decide)).map_prod_eq_prod_map_map
    (s.law 0).aemeasurable (s.law 1).aemeasurable
  rw [(s.law 0).map_eq, (s.law 1).map_eq] at hi
  have h : ∀ᵐ ω ∂P, s.obs 0 ω ≠ s.obs 1 ω := by
    change P {ω | ¬ s.obs 0 ω ≠ s.obs 1 ω} = 0
    simp only [not_not]
    rw [← hnull, ← hi, Measure.map_apply_of_aemeasurable
      ((s.law 0).aemeasurable.prodMk (s.law 1).aemeasurable) hD]
    rfl
  filter_upwards [h] with ω hω
  exact ⟨⟨0, by omega⟩, ⟨1, by omega⟩, hω⟩

end Asymptotics.Threshold

end
