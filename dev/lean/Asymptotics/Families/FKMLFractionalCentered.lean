module

public import Asymptotics.Families.FKMLFractionalAbsorb
public import Asymptotics.Families.FKMLFractionalMean
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Centered moments for the FKML endpoint score decomposition

The centered pole has every positive moment below 1/t. This gives the
slightly enlarged normalization t + δ for any δ > 0. The full score
integral and the gap pushforward identity center the smooth remainder.

## Deviations
The higher absolute moment of the smooth remainder is an input. Its
measurability, integrability and centering are established here.
-/

@[expose] public section
noncomputable section

open MeasureTheory Filter Set Real
namespace Asymptotics.FKMLFractional

variable {t r δ q : ℝ}

private theorem inv_integrable (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    Integrable (fun p ↦ (gap t r p)⁻¹) unitLaw := by
  have hi : Integrable (fun x : ℝ ↦ x ^ (-t)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith [ht.2])
  apply hi.mono' (measurable_gap t r).inv.aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have ha := Real.rpow_pos_of_pos hp.1 t
  have hb := power_le_gap ht.1 hr ⟨hp.1.le,hp.2⟩
  rw [Real.norm_eq_abs, Pi.inv_apply, abs_of_pos (inv_pos.mpr (ha.trans_le hb)),
    Real.rpow_neg hp.1.le]
  exact inv_anti₀ ha hb

theorem basePole_measurable (t r : ℝ) : Measurable (basePole t r) := by
  have hg := measurable_gap t r
  unfold basePole poleTerm
  fun_prop

theorem basePole_integrable (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    Integrable (basePole t r) unitLaw := by
  unfold basePole poleTerm
  simp only [add_zero]
  exact ((inv_integrable ht hr).sub (integrable_const _)).const_mul _

theorem basePole_mean_zero (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1) :
    ∫ p, basePole t r p ∂unitLaw = 0 := by
  have he : ∫ x, x⁻¹ ∂gapLaw t r = ∫ p, (gap t r p)⁻¹ ∂unitLaw :=
    integral_map (measurable_gap t r).aemeasurable (by fun_prop)
  unfold basePole poleTerm
  simp only [add_zero]
  rw [integral_const_mul, integral_sub (inv_integrable ht hr) (integrable_const _), he]
  simp

theorem basePole_power (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hq : 0 ≤ q) (hqt : t * q < 1) :
    Integrable (fun p ↦ |basePole t r p| ^ q) unitLaw := by
  let M := ∫ x, x⁻¹ ∂gapLaw t r
  let C := |1/t-1| * (1+|M|)
  have hi : Integrable (fun x : ℝ ↦ x ^ (-(t * q))) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by linarith)
  apply (hi.const_mul (C ^ q)).mono'
  · have hm := basePole_measurable t r
    fun_prop
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have ha := Real.rpow_pos_of_pos hp.1 t
  have hb := power_le_gap ht.1 hr ⟨hp.1.le,hp.2⟩
  have hc : 1 ≤ p ^ (-t) := by
    simpa using Real.rpow_le_rpow_of_exponent_ge hp.1 hp.2.le (neg_nonpos.mpr ht.1.le)
  have hd : |basePole t r p| ≤ C * p ^ (-t) := by
    unfold basePole poleTerm C
    rw [add_zero, abs_mul, mul_assoc]
    refine mul_le_mul_of_nonneg_left ((abs_sub _ _).trans ?_) (abs_nonneg _)
    rw [abs_of_pos (inv_pos.mpr (ha.trans_le hb)), add_mul, one_mul]
    apply add_le_add
    · rw [Real.rpow_neg hp.1.le]
      exact inv_anti₀ ha hb
    · exact le_mul_of_one_le_right (abs_nonneg M) hc
  rw [Real.norm_eq_abs, abs_of_nonneg (Real.rpow_nonneg (abs_nonneg _) _)]
  have h := Real.rpow_le_rpow (abs_nonneg _) hd hq
  rwa [Real.mul_rpow (show 0 ≤ C by unfold C; positivity) (by positivity),
    ← Real.rpow_mul hp.1.le, neg_mul] at h

theorem basePole_moment_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hδ : 0 < δ) : Moment (t+δ) (basePole t r) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  obtain ⟨s,hs,hu⟩ := exists_between (lt_min ht.2 (lt_add_of_pos_right t hδ))
  have hs0 := ht'.1.trans hs
  have hs1 := (lt_min_iff.mp hu).1
  have hs2 := (lt_min_iff.mp hu).2
  refine ⟨basePole_measurable t r, basePole_integrable ht' hr',
    basePole_mean_zero ht' hr', 1/s,
    ⟨((one_lt_div hs0).mpr hs1).le, (div_le_iff₀ hs0).mpr (by linarith [ht.1])⟩,
    ?_, basePole_power ht' hr' (by positivity) ?_⟩
  · rw [← mul_div_assoc, mul_one]
    exact (one_lt_div hs0).mpr hs2
  · rw [← mul_div_assoc, mul_one]
    exact (div_lt_one hs0).mpr hs

theorem basePole_moment (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hδ : 0 < δ) : Moment (t+δ) (basePole t r) :=
  basePole_moment_closed ⟨ht.1.le,ht.2⟩ hr hδ

theorem smoothTerm_moment_at {b : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    (hq : ∃ q ∈ Icc (1 : ℝ) 2, 1 < b * q ∧
      Integrable (fun p ↦ |smoothTerm t r p| ^ q) unitLaw) :
    Moment b (smoothTerm t r) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [hr.1],hr.2⟩
  have hr'' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  have he := (endpointScore_integrable ht' hr').div_const (1+t/r)
  have hb := basePole_integrable ht' hr''
  refine ⟨?_, he.sub hb, ?_, hq⟩
  · have hg := measurable_gap t r
    have hm := basePole_measurable t r
    unfold smoothTerm endpointScore FKMLFractionalDensity.score
    fun_prop
  · unfold smoothTerm
    rw [integral_sub he hb, integral_div, endpointScore_mean_zero ht' hr',
      basePole_mean_zero ht' hr'', zero_div, sub_zero]

theorem smoothTerm_moment_wide (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    (hq : ∃ q ∈ Icc (1 : ℝ) 2, 1 < t * q ∧
      Integrable (fun p ↦ |smoothTerm t r p| ^ q) unitLaw) :
    Moment t (smoothTerm t r) :=
  smoothTerm_moment_at ⟨ht.1.le,ht.2⟩ hr hq

theorem smoothTerm_moment (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (hq : ∃ q ∈ Icc (1 : ℝ) 2, 1 < t * q ∧
      Integrable (fun p ↦ |smoothTerm t r p| ^ q) unitLaw) :
    Moment t (smoothTerm t r) :=
  smoothTerm_moment_wide ht ⟨hr.1.le, hr.2⟩ hq

end Asymptotics.FKMLFractional
