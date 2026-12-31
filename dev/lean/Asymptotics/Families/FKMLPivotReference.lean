module

public import Asymptotics.Families.FKMLPivotNet
public import Asymptotics.Families.FKMLShiftReference
public import Asymptotics.Families.FKMLStretchReference
import all Asymptotics.Families.FKMLMixedResidual
import all Asymptotics.Families.FKMLStretchReference
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Centered nuisance scores and reference errors in the mixed FKML regime

## Deviations
Issue #114. Location or scale varies at the reference. Only a finite
absolute first moment is used for the corresponding nuisance score.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLMixed

variable {t r d R : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem pivotRef_centered_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Integrable (pivotRef k t r) unitLaw ∧ (∫ p, pivotRef k t r p ∂unitLaw) = 0 := by
  have hr' : r < 1 := by linarith [hr.2]
  have hi := loc_int ht.2 hr'
  have hm := loc_mean ht.2 hr'
  cases k
  · exact ⟨hi, hm⟩
  have hs := (components_closed ht hr 0).integrable (by norm_num)
  have he : pivotRef true t r = fun p ↦ score t r p 0 - locationScore t r p / t := by
    ext p
    simp [pivotRef, score]
  rw [he]
  have hc : (∫ p, score t r p 0 ∂unitLaw) = 0 := by
    simpa [EuclideanSpace.inner_single_right] using
      (moments_closed ht hr).centered (EuclideanSpace.single 0 1)
  exact ⟨hs.sub (hi.div_const t), by rw [integral_sub hs (hi.div_const t),
    integral_div, hm, hc, zero_div, sub_zero]⟩

theorem pivotRef_centered (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Integrable (pivotRef k t r) unitLaw ∧ (∫ p, pivotRef k t r p ∂unitLaw) = 0 :=
  pivotRef_centered_closed k ⟨ht.1.le, ht.2⟩ hr

theorem pivot_ref_integrable_closed (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Measurable (pivotRef k t r) ∧ Integrable (pivotRef k t r) unitLaw := by
  refine ⟨?_, (pivotRef_centered_closed k ht hr).1⟩
  cases k
  · change Measurable (locationScore t r)
    unfold locationScore contribution
    fun_prop
  change Measurable (scaleScore t r)
  unfold scaleScore locationScore contribution quantile tail
  fun_prop

theorem pivot_ref_integrable (k : Bool) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    Measurable (pivotRef k t r) ∧ Integrable (pivotRef k t r) unitLaw :=
  pivot_ref_integrable_closed k ⟨ht.1.le, ht.2⟩ hr

theorem pivot_score_sums_closed (k : Bool) (s : IIDSample P unitLaw) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {ε : ℝ} (he : 0 < ε) :
    ∃ M > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      (∑ i ∈ Finset.range n, |pivotRef k t r (s.obs i w)|) ≤ M * n ∧
      |∑ i ∈ Finset.range n, pivotRef k t r (s.obs i w)| ≤ n * ε := by
  obtain ⟨hmeas, hi⟩ := pivot_ref_integrable_closed k ht hr
  obtain ⟨M, hM, h⟩ := linear_sum s (continuous_abs.measurable.comp hmeas) hi.abs
  refine ⟨M, hM, ?_⟩
  filter_upwards [h, s.empiricalMean_tendsto_ae hmeas hi] with w hw hw'
  rw [(pivotRef_centered_closed k ht hr).2] at hw'
  filter_upwards [hw, hw'.abs.eventually (ge_mem_nhds (by simpa using he :
    |(0 : ℝ)| < ε)), eventually_gt_atTop 0] with n hn hn' hn0
  have hn₀ : 0 < (n : ℝ) := Nat.cast_pos.mpr hn0
  rw [empiricalMean, smul_eq_mul, abs_mul, abs_inv, abs_of_pos hn₀, inv_mul_le_iff₀ hn₀] at hn'
  exact ⟨hn, hn'⟩

theorem pivot_score_sums (k : Bool) (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {ε : ℝ} (he : 0 < ε) :
    ∃ M > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      (∑ i ∈ Finset.range n, |pivotRef k t r (s.obs i w)|) ≤ M * n ∧
      |∑ i ∈ Finset.range n, pivotRef k t r (s.obs i w)| ≤ n * ε :=
  pivot_score_sums_closed k s ⟨ht.1.le, ht.2⟩ hr he

theorem location_reference_error (s : IIDSample P unitLaw)
    (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : 0 < d) (hR : 0 < R) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |b| ≤ 1 / 4 →
      |(n : ℝ) ^ t * b| ≤ R → ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap t r (u i) = pivotGap false (gap t r (s.obs i w)) b) →
      (∑ i ∈ Finset.range n, if d ≤ s.obs i w then
        |pivotRef false t r (u i) - pivotRef false t r (s.obs i w)| else 0) ≤ K * n * |b| := by
  have ht₀ : 0 < t := by linarith [ht.1]
  obtain ⟨K, hK, hw⟩ := reference_error_closed s ht hr hd (show 0 < R / t by positivity)
  refine ⟨K / t, by positivity, ?_⟩
  filter_upwards [hw] with w h
  filter_upwards [h] with n hn b _ hb u hu
  have hv : |(n : ℝ) ^ t * (-b / t)| ≤ R / t := by
    rw [← mul_div_assoc, mul_neg, abs_div, abs_neg, abs_of_pos ht₀]
    exact div_le_div_of_nonneg_right hb ht₀.le
  refine (hn _ hv u ?_).trans_eq ?_
  · intro i hi
    refine ⟨(hu i hi).1, ?_⟩
    rw [(hu i hi).2, mul_div_cancel₀ _ ht₀.ne', sub_neg_eq_add]
    rfl
  rw [abs_div, abs_neg, abs_of_pos ht₀]
  ring

theorem pivot_reference_error (k : Bool) (s : IIDSample P unitLaw)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : 0 < d) (hR : 0 < R) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop, ∀ b : ℝ, |b| ≤ 1 / 4 →
      |(n : ℝ) ^ t * b| ≤ R → ∀ u : ℕ → ℝ, (∀ i < n, u i ∈ Ioo (0 : ℝ) 1 ∧
        gap t r (u i) = pivotGap k (gap t r (s.obs i w)) b) →
      (∑ i ∈ Finset.range n, if d ≤ s.obs i w then
        |pivotRef k t r (u i) - pivotRef k t r (s.obs i w)| else 0) ≤ K * n * |b| := by
  cases k
  · exact location_reference_error s ⟨ht.1.le, ht.2⟩ hr hd hR
  obtain ⟨K, hK, hw⟩ := stretch_reference_error s ht hr hd hR
  refine ⟨K, hK, ?_⟩
  filter_upwards [hw] with w h
  filter_upwards [h] with n hn b hb' hb u hu
  apply hn b hb u
  intro i hi
  refine ⟨(hu i hi).1, ?_⟩
  have hpos : 0 < 1 + b := by linarith [(abs_le.mp hb').1]
  rw [(hu i hi).2, pivotGap, ite_eq_left rfl, mul_div_cancel₀ _ hpos.ne']

end Asymptotics.FKMLMixed
