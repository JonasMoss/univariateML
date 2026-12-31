module

public import Asymptotics.Families.FKMLMixedOptimizer
public import Asymptotics.Families.FKMLFractionalResidual
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Centering the mixed FKML endpoint score

## Deviations
Issue #114. This is the derivative for an outward shift at fixed scale
and shapes, evaluated at truth. The opposite endpoint may be unbounded.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Face
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

/-- Remainder after removing the centered inverse-gap score. -/
def remainder (t r p : ℝ) := FKMLFractionalDensity.score t r p - basePole t r p

theorem shift_eq (t r p : ℝ) :
    FKMLFractionalDensity.score t r p = -locationScore t r p / t := by
  unfold FKMLFractionalDensity.score locationScore contribution
  rw [sub_sub_cancel, add_comm ((1 - p) ^ (r - 1))]
  simp only [div_eq_mul_inv, mul_inv_rev]
  ring

private theorem contrib_int (ht : t < 1) : Integrable (contribution t r) unitLaw := by
  have hi : Integrable (fun u : ℝ ↦ u ^ (-t)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  apply (hi.const_mul (1 - t)).mono'
    (by apply Measurable.aestronglyMeasurable; unfold contribution; fun_prop)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  exact contribution_bound ht hu

private theorem loc_int (ht : t < 1) (hr : r < 1) :
    Integrable (locationScore t r) unitLaw := by
  have h := contrib_int (r := t) hr
  exact ((reflection.integrable_comp h.aestronglyMeasurable).mpr h).sub (contrib_int ht)

private theorem loc_mean (ht : t < 1) (hr : r < 1) :
    ∫ u, locationScore t r u ∂unitLaw = 0 := by
  have hf : Tendsto (fun x : ℝ ↦ 1 - x) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun x : ℝ ↦ 1 - x) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    filter_upwards [self_mem_nhdsWithin] with x hx using sub_pos.mpr hx
  have hlim : Tendsto (displacement t r) (𝓝[<] 1) (𝓝 0) := by
    unfold displacement
    simpa [Function.comp_def, displacement, add_comm] using (left_limit (b := t) hr).comp hf
  have hi : IntervalIntegrable (locationScore t r) volume 0 1 := by
    rw [intervalIntegrable_iff_integrableOn_Ioo_of_le zero_le_one]
    exact loc_int ht hr
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_tendsto zero_lt_one
    (fun _ hu ↦ displacement_deriv hu) hi (left_limit ht) hlim
  rwa [intervalIntegral.integral_of_le zero_le_one, integral_Ioc_eq_integral_Ioo, sub_zero] at h

variable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
include ht hr

theorem remainder_bound (hp : p ∈ Ioo (0 : ℝ) 1) :
    |remainder t r p| ≤ (56 + |∫ x, x⁻¹ ∂gapLaw t r|) *
      (if p ≤ 1 / 2 then p ^ (1 - 2 * t) else (1 - p) ^ (-(1 / 2 : ℝ))) := by
  let m := ∫ x, x⁻¹ ∂gapLaw t r
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hpt := Real.rpow_pos_of_pos hp.1 t
  have hb := power_le_gap ht0 hr' (p := p) ⟨hp.1.le, hp.2⟩
  have hg := hpt.trans_le hb
  have hc := exponent ht
  have hm : |(1 / t - 1) * m| ≤ |m| := by
    rw [abs_mul, abs_of_pos (sub_pos.mpr hc.1)]
    exact mul_le_of_le_one_left (abs_nonneg _) (by linarith [hc.2])
  rw [remainder, basePole, poleTerm, add_zero, mul_sub, ← div_eq_mul_inv, ← sub_add]
  apply (abs_add_le _ _).trans
  rw [add_mul]
  split
  · rename_i hl
    have hsmall : |gap t r p * FKMLFractionalDensity.score t r p - (1 / t - 1)| ≤
        56 * p ^ (1 - t) := FKMLFractionalDensity.pole_error ht hr' ⟨hp.1, hl⟩
    apply add_le_add _ (hm.trans (le_mul_of_one_le_right (abs_nonneg _) ?_))
    · rw [show FKMLFractionalDensity.score t r p - (1 / t - 1) / gap t r p =
          (gap t r p * FKMLFractionalDensity.score t r p - (1 / t - 1)) / gap t r p by
            field_simp, abs_div, abs_of_pos hg, show 1 - 2 * t = 1 - t - t by ring,
          Real.rpow_sub hp.1, ← mul_div_assoc]
      exact (div_le_div_of_nonneg_right hsmall hg.le).trans
        (div_le_div_of_nonneg_left ((abs_nonneg _).trans hsmall) hpt hb)
    simpa using Real.rpow_le_rpow_of_exponent_ge hp.1 hp.2.le
      (show 1 - 2 * t ≤ 0 by linarith [ht.1])
  rename_i hl
  have hu : 1 - p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩
  let B := (1 - p) ^ (-(1 / 2 : ℝ))
  have hB : 1 ≤ B := by
    simpa [B] using Real.rpow_le_rpow_of_exponent_ge hu.1 hu.2.le
      (show -(1 / 2 : ℝ) ≤ 0 by norm_num)
  have hp' : p ≤ p ^ t := by
    simpa using Real.rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ht.2.le
  have h₁ : |contribution t r p| ≤ 2 := by
    refine (contribution_bound ht.2 hp).trans ?_
    rw [Real.rpow_neg hp.1.le, ← div_eq_mul_inv, div_le_iff₀ hpt]
    linarith
  have h₂ : |contribution r t (1 - p)| ≤ 2 * B := by
    refine (contribution_bound (by linarith [hr.2]) hu).trans ?_
    exact mul_le_mul (by linarith [hr.1])
      (Real.rpow_le_rpow_of_exponent_ge hu.1 hu.2.le (by linarith [hr.2]))
      (Real.rpow_nonneg hu.1.le _) (by norm_num)
  have h₃ : |(1 / t - 1) / gap t r p| ≤ 2 := by
    rw [abs_div, abs_of_pos (sub_pos.mpr hc.1), abs_of_pos hg, div_le_iff₀ hg]
    linarith [hc.2]
  apply add_le_add _ (hm.trans (le_mul_of_one_le_right (abs_nonneg _) hB))
  refine (abs_sub _ _).trans ((add_le_add_right h₃ _).trans ?_)
  rw [shift_eq, abs_div, abs_neg, abs_of_pos ht0, locationScore, ← le_sub_iff_add_le,
    div_le_iff₀ ht0]
  change _ ≤ (56 * B - 2) * t
  nlinarith [abs_sub (contribution r t (1 - p)) (contribution t r p), ht.1]

omit ht hr in
theorem measurable_remainder (t r : ℝ) : Measurable (remainder t r) := by
  have h := basePole_measurable t r
  unfold remainder FKMLFractionalDensity.score
  fun_prop

private theorem power_int {q : ℝ} (hq : 0 ≤ q) (hq2 : q < 2) (hqt : (2 * t - 1) * q < 1) :
    Integrable (fun u ↦ |remainder t r u| ^ q) unitLaw := by
  let C := 56 + |∫ x, x⁻¹ ∂gapLaw t r|
  have hC : 0 ≤ C := by unfold C; positivity
  have hi : Integrable (fun u : ℝ ↦ u ^ ((1 - 2 * t) * q)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  have hj : Integrable (fun u : ℝ ↦ u ^ (-(1 / 2 : ℝ) * q)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  have hk := (reflection.integrable_comp hj.aestronglyMeasurable).mpr hj
  have hm := measurable_remainder t r
  apply ((hi.add hk).const_mul (C ^ q)).mono' (by fun_prop)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  have hx := hu.1
  have hy := sub_pos.mpr hu.2
  rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
  refine (Real.rpow_le_rpow (abs_nonneg _) (remainder_bound ht hr hu) hq).trans ?_
  change _ ≤ C ^ q * (u ^ ((1 - 2 * t) * q) + (1 - u) ^ (-(1 / 2 : ℝ) * q))
  rw [Real.rpow_mul hx.le, Real.rpow_mul hy.le]
  split
  · rw [Real.mul_rpow hC (by positivity)]
    exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (by positivity)) (by positivity)
  rw [Real.mul_rpow hC (by positivity)]
  exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_left (by positivity)) (by positivity)

theorem remainder_moment : Moment t (remainder t r) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr1 : r < 1 := by linarith [hr.2]
  have hi := basePole_integrable (t := t) (r := r) ⟨ht0, ht.2⟩ ⟨hr.1, hr1.le⟩
  have hj : Integrable (FKMLFractionalDensity.score t r) unitLaw := by
    rw [show FKMLFractionalDensity.score t r =
        fun u ↦ -locationScore t r u / t from funext (shift_eq t r)]
    exact (loc_int ht.2 hr1).neg.div_const _
  refine ⟨measurable_remainder t r, hj.sub hi, ?_, ?_⟩
  · unfold remainder
    rw [integral_sub hj hi, basePole_mean_zero ⟨ht0, ht.2⟩ ⟨hr.1, hr1.le⟩]
    simp_rw [shift_eq]
    rw [integral_div, integral_neg, loc_mean ht.2 hr1, neg_zero, zero_div, sub_zero]
  have he := exponent ht
  have ht' : 0 < 2 * t - 1 := by linarith [ht.1]
  have h3 : 1 / t < 1 / (2 * t - 1) := by
    rw [div_lt_div_iff₀ ht0 ht']
    linarith [ht.2]
  obtain ⟨q, hl, hu⟩ := exists_between (lt_min he.2 h3)
  obtain ⟨hq, hq'⟩ := lt_min_iff.mp hu
  rw [lt_div_iff₀ ht'] at hq'
  exact ⟨q, ⟨(he.1.trans hl).le, hq.le⟩, by rwa [mul_comm, ← div_lt_iff₀ ht0],
    power_int ht hr (by linarith [he.1]) hq (by rwa [mul_comm])⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem remainder_small (s : IIDSample P unitLaw) :
    Tendsto (fun i ↦ scaledSum s (remainder t r) t i.1 i.2) (highProbability P) (𝓝 0) :=
  (remainder_moment ht hr).small s

end Asymptotics.FKMLMixed
