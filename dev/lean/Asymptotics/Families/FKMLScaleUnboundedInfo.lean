module

public import Asymptotics.Families.FKMLScaleIncrement
public import Asymptotics.Families.FKMLMixedScaleJoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML information with an unbounded opposite tail

## Deviations
Issue #114. The opposite shape is nonpositive. The derivative is
controlled in relative gap units, without requiring a finite mean gap.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLRegular Asymptotics.FKMLGlobal Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

theorem unbounded_gap_pos (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) : 0 < gap t r p :=
  (rpow_pos_of_pos hp.1 _).trans_le (power_le_gap (by linarith [ht.1])
    ⟨hr.1, by linarith [hr.2]⟩ ⟨hp.1.le, hp.2⟩)

/-- Pass from the local increment inequality to a weighted derivative bound. -/
theorem relative_slope (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) {W : ℝ}
    (h : ∀ u ∈ Ioo (0 : ℝ) 1, |gap t r u - gap t r p| ≤ (1 + gap t r p) / 2 →
      |S t r u - S t r p| ≤ W * (|gap t r u - gap t r p| / (1 + gap t r p))) :
    (1 + gap t r p) * |slopeS t r p| ≤ W := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hg := unbounded_gap_pos ht hr hp
  have hj := jac_pos (r := r) ht0 hp
  have hlim := ((gap_continuousAt t r hp).tendsto.sub_const (gap t r p)).abs
  rw [sub_self, abs_zero] at hlim
  have hd := (derivS (r := r) ht0 hp).tendsto_slope.abs
  have he := (gap_deriv (r := r) ht0 hp).tendsto_slope.abs
  have hle : |slopeS t r p * jac t r p| ≤ W * (|jac t r p| / (1 + gap t r p)) := by
    apply le_of_tendsto_of_tendsto hd ((he.div_const _).const_mul _)
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioo_mem_nhds hp.1 hp.2),
      mem_nhdsWithin_of_mem_nhds (hlim.eventually (ge_mem_nhds
        (show 0 < (1 + gap t r p) / 2 by positivity)))] with u hu hw
    rw [slope_def_field, slope_def_field, abs_div, abs_div]
    apply (div_le_div_of_nonneg_right (h u hu hw) (abs_nonneg _)).trans
    exact le_of_eq (by ring)
  rw [abs_mul, abs_of_pos hj, ← mul_div_assoc, le_div_iff₀ (by positivity)] at hle
  exact le_of_mul_le_mul_right (by linarith) hj

variable (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
include ht hr

private theorem weighted_int :
    Integrable (fun p ↦ (1 + gap t r p) * |slopeS t r p|) unitLaw := by
  obtain ⟨W,_,hi,_,h⟩ := scale_lipschitz ht hr
  have hm := measurable_gap t r
  have hs := measurable_slopeS t r
  apply hi.mono' (by fun_prop)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have hg := unbounded_gap_pos ht hr hp
  rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
  exact relative_slope ht hr hp (fun u hu hw ↦ (h p hp u hu hw).1)

theorem unbounded_slope_int : Integrable (slopeS t r) unitLaw := by
  apply (weighted_int ht hr).mono' (measurable_slopeS t r).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  rw [Real.norm_eq_abs, add_mul, one_mul]
  exact le_add_of_nonneg_right (mul_nonneg (unbounded_gap_pos ht hr hp).le (abs_nonneg _))

theorem unbounded_curv_int : Integrable (scaleCurv t r) unitLaw := by
  apply (weighted_int ht hr).mono' ((measurable_gap t r).mul
    (measurable_slopeS t r)).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  rw [Pi.mul_apply, Real.norm_eq_abs, abs_mul, abs_of_pos (unbounded_gap_pos ht hr hp), add_mul]
  exact le_add_of_nonneg_left (by positivity)

theorem unbounded_information :
    (∫ p, scaleCurv t r p ∂unitLaw) = info t r 0 0 :=
  scale_information_of_integrable ht ⟨hr.1, by linarith [hr.2]⟩ (unbounded_curv_int ht hr)

end Asymptotics.FKMLMixed
