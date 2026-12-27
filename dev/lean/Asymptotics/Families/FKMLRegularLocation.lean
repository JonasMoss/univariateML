module

public import Asymptotics.Families.FKMLFractionalPair
public import Asymptotics.Basic.Limit
import Mathlib.Tactic
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic

set_option linter.style.header false

/-!
# Location information below the FKML critical lines

For a quantile shift measured in true scale units, the CDF displacement
at probability p is minus the reciprocal quantile derivative. Each term
of its derivative has a power envelope controlled by just one shape.

## Deviations
This is a score limit at truth for issue #114. It does not give
a likelihood expansion or a limit theorem for the fitted parameters.
-/

@[expose] public section
noncomputable section
open Real MeasureTheory Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLRegular

variable {a b p : ℝ}

def displacement (a b p : ℝ) : ℝ := -(p ^ (a - 1) + (1 - p) ^ (b - 1))⁻¹

def contribution (a b p : ℝ) : ℝ :=
  (1 - a) * p ^ (a - 2) / (p ^ (a - 1) + (1 - p) ^ (b - 1)) ^ 2

def locationScore (a b p : ℝ) : ℝ :=
  contribution b a (1 - p) - contribution a b p

theorem displacement_deriv (hp : p ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (displacement a b) (locationScore a b p) p := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hi := hasDerivAt_id' p
  have hd := (hi.rpow_const (p := a - 1) (.inl hx.ne')).add
    ((hi.const_sub 1).rpow_const (p := b - 1) (.inl hy.ne'))
  have hne : p ^ (a - 1) + (1 - p) ^ (b - 1) ≠ 0 := by positivity
  convert (hd.inv hne).neg using 1 <;> try rfl
  simp only [locationScore, contribution, sub_sub_cancel, Pi.add_apply]
  rw [add_comm ((1 - p) ^ (b - 1)), show a - 1 - 1 = a - 2 by ring, show b - 1 - 1 = b - 2 by ring]
  ring

theorem contribution_bound (ha : a < 1) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |contribution a b p| ≤ (1 - a) * p ^ (-a) := by
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hc := sub_pos.mpr ha
  unfold contribution
  rw [abs_of_pos (by positivity)]
  calc
    _ ≤ (1 - a) * p ^ (a - 2) / (p ^ (a - 1)) ^ 2 :=
      div_le_div_of_nonneg_left (by positivity) (by positivity)
        (pow_le_pow_left₀ (by positivity) (le_add_of_nonneg_right (by positivity)) 2)
    _ = _ := by
      rw [mul_div_assoc, ← Real.rpow_mul_natCast hx.le, ← Real.rpow_sub hx]
      norm_num
      ring_nf
      simp

theorem power_memLp (ha : a < 1 / 2) : MemLp (fun u : ℝ ↦ u ^ (-a)) 2 unitLaw := by
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  have h : Integrable (fun u : ℝ ↦ u ^ ((-a) * (↑(2 : ℕ) : ℝ))) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by norm_num; linarith)
  apply h.congr
  unfold unitLaw
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  exact Real.rpow_mul_natCast hu.1.le _ _

theorem contribution_memLp (ha : a < 1 / 2) : MemLp (contribution a b) 2 unitLaw := by
  have hi := power_memLp ha
  apply (hi.const_mul (1 - a)).mono' (by
    apply Measurable.aestronglyMeasurable
    unfold contribution
    fun_prop)
  unfold unitLaw
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  rw [Real.norm_eq_abs]
  exact contribution_bound (by linarith) hu

theorem reflection : MeasurePreserving (fun p : ℝ ↦ 1 - p) unitLaw unitLaw := by
  have hm := (volume.measurePreserving_sub_left (1 : ℝ)).restrict_preimage
    (measurableSet_Ioo (a := (0 : ℝ)) (b := 1))
  have he : (fun x : ℝ ↦ 1 - x) ⁻¹' Ioo (0 : ℝ) 1 = Ioo 0 1 := by
    ext x
    change (0 < 1 - x ∧ 1 - x < 1) ↔ (0 < x ∧ x < 1)
    constructor <;> intro h <;> constructor <;> linarith [h.1,h.2]
  rw [he] at hm
  exact hm

theorem locationScore_memLp (ha : a < 1 / 2) (hb : b < 1 / 2) :
    MemLp (locationScore a b) 2 unitLaw :=
  ((contribution_memLp (b := a) hb).comp_measurePreserving reflection).sub
    (contribution_memLp ha)

theorem left_limit (ha : a < 1) :
    Tendsto (displacement a b) (𝓝[>] 0) (𝓝 0) := by
  have h : Tendsto (fun p : ℝ ↦ p ^ (1 - a)) (𝓝[>] 0) (𝓝 0) := by
    simpa [Real.zero_rpow (sub_pos.mpr ha).ne'] using
      (Real.continuousAt_rpow_const 0 (1 - a) (.inr (sub_pos.mpr ha).le)).continuousWithinAt
        (s := Ioi 0) |>.tendsto
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (by simpa using h.neg) tendsto_const_nhds
  · filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with x hx
    have hx0 := hx.1
    have hx1 := sub_pos.mpr hx.2
    simp only [displacement, neg_le_neg_iff]
    rw [show 1 - a = -(a - 1) by ring, Real.rpow_neg hx0.le]
    exact inv_anti₀ (by positivity) (le_add_of_nonneg_right (by positivity))
  · filter_upwards [Ioo_mem_nhdsGT (zero_lt_one : (0 : ℝ) < 1)] with x hx
    have hx0 := hx.1
    have hx1 := sub_pos.mpr hx.2
    unfold displacement
    exact neg_nonpos.mpr (by positivity)

theorem locationScore_mean (ha : a < 1 / 2) (hb : b < 1 / 2) :
    ∫ u, locationScore a b u ∂unitLaw = 0 := by
  have hf : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have hr : Tendsto (displacement a b) (𝓝[<] 1) (𝓝 0) := by
    unfold displacement
    simpa [Function.comp_def, displacement, add_comm] using
      (left_limit (a := b) (b := a) (by linarith)).comp hf
  have hi : IntervalIntegrable (locationScore a b) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact (locationScore_memLp ha hb).integrable (by norm_num)
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ displacement_deriv hu) hi (left_limit (by linarith)) hr
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h

/-- The cumulative score recovers the CDF displacement at every interior quantile. -/
theorem locationScore_integral (ha : a < 1 / 2) (hb : b < 1 / 2) (hp : p ∈ Ioo (0 : ℝ) 1) :
    ∫ u in Ioo 0 p, locationScore a b u = displacement a b p := by
  have hi : IntervalIntegrable (locationScore a b) volume 0 p := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le hp.1.le]
    exact (show IntegrableOn (locationScore a b) (Ioo 0 1) volume from
      (locationScore_memLp ha hb).integrable (by norm_num)).mono_set
        (Ioo_subset_Ioo le_rfl hp.2.le)
  have hr := (displacement_deriv (a := a) (b := b) hp).continuousAt.continuousWithinAt
    (s := Iio p) |>.tendsto
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto hp.1
    (fun _ hu ↦ displacement_deriv ⟨hu.1, hu.2.trans hp.2⟩) hi (left_limit (by linarith)) hr
  rwa [intervalIntegral.integral_of_le hp.1.le, integral_Ioc_eq_integral_Ioo, sub_zero] at h

/-- Fisher information in the standardized pure location direction is strictly positive. -/
theorem locationInformation_pos (ha : a < 1 / 2) (hb : b < 1 / 2) :
    0 < ∫ u, (locationScore a b u) ^ 2 ∂unitLaw := by
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (locationScore_memLp ha hb).integrable_sq).mp hz
  have hp : (1 / 2 : ℝ) ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num
  have h : displacement a b (1 / 2) = 0 := by
    rw [← locationScore_integral ha hb hp]
    apply integral_eq_zero_of_ae
    filter_upwards [ae_mono (show volume.restrict (Ioo 0 (1 / 2 : ℝ)) ≤ unitLaw from
      Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2.le) le_rfl) he] with u hu
    exact sq_eq_zero_iff.mp hu
  have hq := sub_pos.mpr hp.2
  exact (show displacement a b (1 / 2) < 0 from neg_neg_of_pos (by positivity)).ne h

open ProbabilityTheory

theorem centered_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P unitLaw) {f : ℝ → ℝ}
    (hf : Measurable f) (h₂ : MemLp f 2 unitLaw) (hzero : ∫ u, f u ∂unitLaw = 0) :
    TendstoInDistribution (normalizedScore s f) atTop id (fun _ ↦ P)
      (gaussianReal 0 (∫ u, (f u) ^ 2 ∂unitLaw).toNNReal) := by
  let X := fun i ω ↦ f (s.obs i ω)
  have hm : (∫ ω, X 0 ω ∂P) = 0 :=
    ((s.law 0).integral_comp h₂.aestronglyMeasurable).trans hzero
  have hv : Var[X 0; P] = ∫ u, (f u) ^ 2 ∂unitLaw := by
    have hx : AEMeasurable (X 0) P := hf.comp_aemeasurable (s.law 0).aemeasurable
    rw [variance_eq_integral hx, hm]
    simp only [sub_zero]
    exact (s.law 0).integral_comp h₂.integrable_sq.aestronglyMeasurable
  have hg : HasLaw id (gaussianReal 0 Var[X 0; P].toNNReal)
      (gaussianReal 0 (∫ u, (f u) ^ 2 ∂unitLaw).toNNReal) := by
    rw [hv]
    exact ⟨aemeasurable_id, Measure.map_id⟩
  have h := tendstoInDistribution_inv_sqrt_mul_sum_sub hg ((s.law 0).memLp_comp h₂)
    (s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)) (fun i ↦ (s.identDistrib i 0).comp hf)
  rw [hm] at h
  refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore, X, smul_eq_mul]

/-- Gaussian limit of the location score at truth in the common iid quantile sample. -/
theorem locationScore_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] (s : IIDSample P unitLaw) (ha : a < 1 / 2) (hb : b < 1 / 2) :
    TendstoInDistribution (normalizedScore s (locationScore a b)) atTop id (fun _ ↦ P)
      (gaussianReal 0 (∫ u, (locationScore a b u) ^ 2 ∂unitLaw).toNNReal) := by
  exact centered_clt s (by unfold locationScore contribution; fun_prop)
    (locationScore_memLp ha hb) (locationScore_mean ha hb)

end Asymptotics.FKMLRegular
