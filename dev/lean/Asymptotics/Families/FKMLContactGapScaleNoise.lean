module

public import Asymptotics.Families.FKMLContactRegularLocScaleScore
public import Asymptotics.Families.FKMLContactShapeNoise
import all Asymptotics.Families.FKMLContactShapeNoise
import all Asymptotics.Families.FKMLContactRegularLocScaleScore
import all Asymptotics.Families.FKMLFractionalIntegrable
import all Asymptotics.Families.FKMLMixedResidual
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # The fractional scale score remainder at FKML contact

Issue #142. After division by 1+t the reflected anchored score has the
same leading pole as the fractional endpoint score. The remaining
centered term has a moment of order strictly greater than 1/t.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

variable {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1)

private def scaleNoise (t p : ℝ) := anchoredScore t (1-p)/(1+t) - basePole t 1 p

private theorem scaleNoise_meas (t : ℝ) : Measurable (scaleNoise t) :=
  (((anchored_measurable t).comp reflection.measurable).div_const _).sub (basePole_measurable t 1)

include ht

private theorem scaleNoise_lp {q : ℝ} (hq : q ∈ Icc (1:ℝ) 2) (hp : (2*t-1)*q < 1) :
    MemLp (scaleNoise t) (ENNReal.ofReal q) unitLaw := by
  have h0 : 0 < q := lt_of_lt_of_le one_pos hq.1
  have ht0 : 0 < t := by linarith [ht.1]
  have h2 : ENNReal.ofReal q ≤ 2 := by simpa using ENNReal.ofReal_le_ofReal hq.2
  have hR : MemLp (remainder t 1) (ENNReal.ofReal q) unitLaw := by
    rw [← integrable_norm_rpow_iff (measurable_remainder _ _).aestronglyMeasurable
      (by positivity) ENNReal.ofReal_ne_top,ENNReal.toReal_ofReal h0.le]
    simp only [norm_eq_abs]
    exact power_moment (a:=1-2*t) (K:=56+|∫ x, x⁻¹ ∂gapLaw t 1|)
      (measurable_remainder _ _) (by positivity) h0.le (by linarith)
      (fun _ ↦ rem_bound ⟨ht.1.le,ht.2⟩)
  have hU : MemLp (fun u ↦ (u+u^t/t)*locationScore t 1 u) 2 unitLaw := by
    apply (memLp_const (3*(1-t))).mono'
      (by apply Measurable.aestronglyMeasurable; unfold locationScore contribution; fun_prop)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    have hx := hu.1
    have hl : u ≤ u^t := self_le_rpow_of_le_one hx.le hu.2.le ht.2.le
    have hu2 : u^t/t ≤ 2*u^t := by
      rw [div_le_iff₀ ht0]
      nlinarith [mul_le_mul_of_nonneg_left ht.1.le (rpow_nonneg hx.le t)]
    rw [norm_eq_abs,abs_mul,abs_of_nonneg (by positivity : 0 ≤ u+u^t/t)]
    apply (mul_le_mul (show u+u^t/t ≤ 3*u^t by linarith)
      (loc_bound ht.2 hu) (abs_nonneg _) (by positivity)).trans_eq
    rw [rpow_neg hx.le]
    have ht' := rpow_pos_of_pos hx t
    field_simp
  apply (hR.add (((hU.sub (memLp_const (1:ℝ))).mul_const (1+t)⁻¹).mono_exponent h2)).ae_eq
  filter_upwards with u
  simp only [Pi.add_apply,Pi.sub_apply,scaleNoise,remainder,shift_eq]
  change -locationScore t 1 u/t - basePole t 1 u +
    ((u+u^t/t)*locationScore t 1 u-1)*(1+t)⁻¹ = _
  simp [anchoredScore,scaleScore,quantile,locationScore,FKMLGlobal.tail,ht0.ne']
  field_simp
  ring

private theorem scaleNoise_mean (hi : Integrable (scaleNoise t) unitLaw) :
    ∫ p, scaleNoise t p ∂unitLaw = 0 := by
  have ht' : t ∈ Ioo (0:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr : (1:ℝ) ∈ Icc (-1:ℝ) 1 := ⟨by norm_num,le_rfl⟩
  have hb := basePole_integrable ht' hr
  let f := fun u ↦ anchoredScore t (1-u)
  have hf : Integrable f unitLaw := by
    have he : f = fun u ↦ (scaleNoise t u + basePole t 1 u)*(1+t) := by
      funext u
      rw [scaleNoise,sub_add_cancel,div_mul_cancel₀ _ (by linarith [ht.1])]
    rw [he]
    exact (hi.add hb).mul_const _
  have ha : Integrable (anchoredScore t) unitLaw := by
    simpa [f,Function.comp_def] using (reflection.integrable_comp hf.aestronglyMeasurable).mpr hf
  have hd : Tendsto (displacement 1 t) (𝓝[<] 1) (𝓝 0) := by
    have hu : Tendsto (fun x : ℝ ↦ 1-x) (𝓝[<] 1) (𝓝[>] 0) := by
      rw [tendsto_nhdsWithin_iff]
      constructor
      · simpa using ((show Continuous (fun x : ℝ ↦ 1-x) by fun_prop).continuousAt
          (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
      filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
    unfold displacement
    simpa [Function.comp_def,displacement,add_comm] using
      (left_limit (a := t) (b := 1) ht.2).comp hu
  have hR : Tendsto (flux t) (𝓝[<] 1) (𝓝 0) := by
    unfold flux
    simpa only [zero_add] using hd.add (contact_flux_right ⟨by linarith [ht.1],ht.2⟩)
  have hI : IntervalIntegrable (anchoredScore t) volume 0 1 :=
    (intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one).mpr ha
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ flux_deriv hu) hI (flux_left_zero t) hR
  rw [intervalIntegral.integral_of_le zero_le_one,integral_Ioc_eq_integral_Ioo,sub_zero] at h
  change ∫ u, anchoredScore t u ∂unitLaw = 0 at h
  have hz : ∫ u, f u ∂unitLaw = 0 :=
    ((HasLaw.mk reflection.measurable.aemeasurable reflection.map_eq).integral_comp
      (anchored_measurable t).aestronglyMeasurable).trans h
  change ∫ u, f u/(1+t) - basePole t 1 u ∂unitLaw = 0
  rw [integral_sub (hf.div_const _) hb,integral_div,hz,zero_div,basePole_mean_zero ht' hr,sub_zero]

omit ht
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw)

theorem scale_noise_small (ht : t ∈ Ioo (1/2:ℝ) 1) :
    Tendsto (fun i ↦ scaledSum s (fun p ↦ anchoredScore t (1-p)/(1+t) - basePole t 1 p)
      t i.1 i.2) (highProbability P) (𝓝 0) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h1 : 1 < 1/t := (lt_div_iff₀ ht0).mpr (by linarith [ht.2])
  have h2 : 1/t < 2 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  have ha : 0 < 2*t-1 := by linarith [ht.1]
  have h3 : 1/t < 1/(2*t-1) := by
    rw [div_lt_div_iff₀ ht0 ha]
    linarith [ht.2]
  obtain ⟨q,hl,hu⟩ := exists_between (lt_min h2 h3)
  obtain ⟨hq,hq'⟩ := lt_min_iff.mp hu
  rw [lt_div_iff₀ ha,mul_comm] at hq'
  have hq0 := one_pos.trans (h1.trans hl)
  have hq1 : q ∈ Icc (1:ℝ) 2 := ⟨(h1.trans hl).le,hq.le⟩
  have h := scaleNoise_lp ht hq1 hq'
  have hi := h.integrable (by simpa using ENNReal.ofReal_le_ofReal hq1.1)
  refine moment_small s hq1 (by rwa [mul_comm,← div_lt_iff₀ ht0]) (scaleNoise_meas _) hi
    (scaleNoise_mean ht hi) ?_
  simpa only [scaleNoise,norm_eq_abs,ENNReal.toReal_ofReal hq0.le] using
    h.integrable_norm_rpow (by positivity) ENNReal.ofReal_ne_top

theorem scale_noise_limit (ht : t ∈ Ioo (1/2:ℝ) 1) :
    TendstoInMeasure P (scaledSum s (fun p ↦ anchoredScore t (1-p)/(1+t) - basePole t 1 p) t)
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  have h := Metric.tendsto_nhds.mp (scale_noise_small s ht) ε hε
  rw [highProbability_iff] at h
  simpa only [not_lt] using h

end Asymptotics.FKMLContact
