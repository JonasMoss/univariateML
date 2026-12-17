module

public import Asymptotics.Families.LeftEMGEdgeSample
import Asymptotics.ExpFamily.DataTransform
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-!
# Translated exponential truth at the EMG edge

## Deviations

Use a strictly open support for the Lebesgue density. The value assigned
at its single endpoint has no effect on the probability measure. The
affine extension of the log density is integrable on that measure.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEMGEdgeTruth
open LeftEMGEdgeSample

noncomputable def truthLog (e c x : ℝ) := log c - c * (x - e)

noncomputable def pdf (e c x : ℝ) := if e < x then exp (truthLog e c x) else 0

variable {e c : ℝ}

theorem prob (hc : 0 < c) : IsProbabilityMeasure (translated e c) :=
  (Measure.isProbabilityMeasure_map_iff
    (show Measurable (fun x : ℝ ↦ e + x) by fun_prop).aemeasurable).mpr
    (isProbabilityMeasure_expMeasure hc)

theorem truth_law (hc : 0 < c) :
    translated e c = volume.withDensity (fun x ↦ ENNReal.ofReal (pdf e c x)) := by
  let t : ℝ ≃ᵐ ℝ := MeasurableEquiv.addLeft e
  have hm : Measurable (exponentialPDF c) :=
    (measurable_exponentialPDFReal c).ennreal_ofReal
  have hv : (volume : Measure ℝ).map t = volume :=
    Measure.IsAddLeftInvariant.map_add_left_eq_self (μ := volume) e
  rw [translated,TauCeti.Probability.expMeasure_eq_withDensity]
  change (volume.withDensity (exponentialPDF c)).map t = _
  rw [IIDSample.map_withDensity_equiv t hm,hv]
  apply withDensity_congr_ae
  filter_upwards [volume.ae_ne e] with x hx
  have ht : t.symm x = x - e := by
    simp [t,MeasurableEquiv.addLeft,sub_eq_add_neg,add_comm]
  rw [Function.comp_apply,ht,pdf]
  rcases lt_or_gt_of_ne hx with h | h
  · rw [exponentialPDF_of_neg (sub_neg.mpr h),ite_eq_right h.not_gt,ENNReal.ofReal_zero]
  · rw [exponentialPDF_of_nonneg (sub_nonneg.mpr h.le),ite_eq_left h,truthLog,
      sub_eq_add_neg (log c),exp_add,exp_log hc]

theorem pdf_measurable (_hc : 0 < c) : Measurable (pdf e c) := by
  unfold pdf truthLog
  exact Measurable.ite measurableSet_Ioi (by fun_prop) measurable_const

theorem pdf_nonneg (_hc : 0 < c) (x : ℝ) : 0 ≤ pdf e c x := by
  unfold pdf
  split
  · exact (exp_pos _).le
  · exact le_rfl

theorem pdf_bound (hc : 0 < c) (x : ℝ) : pdf e c x ≤ c := by
  unfold pdf
  split
  next h =>
    exact (exp_le_exp.mpr (sub_le_self (log c)
      (mul_nonneg hc.le (sub_nonneg.mpr h.le)))).trans_eq (exp_log hc)
  next => exact hc.le

theorem truth_integrable (hc : 0 < c) :
    Integrable (truthLog e c) (translated e c) := by
  let _ := isProbabilityMeasure_expMeasure hc
  have ht : Measurable (truthLog e c) := by unfold truthLog; fun_prop
  rw [translated,integrable_map_measure ht.aestronglyMeasurable (by fun_prop)]
  have hi : Integrable (fun x : ℝ ↦ x) (expMeasure c) := by
    simpa using TauCeti.Probability.integrable_pow_expMeasure hc 1
  simpa [truthLog,Function.comp_def] using!
    (integrable_const (log c)).sub (hi.const_mul c)

theorem left_pos (hc : 0 < c) {m : ℝ} (h : e < m) :
    0 < translated e c (Iio m) := by
  let _ := isProbabilityMeasure_expMeasure hc
  let a := (m - e) / 2
  have ha : 0 < a := half_pos (sub_pos.mpr h)
  have hp : 0 < (expMeasure c).real (Iic a) := by
    rw [← cdf_eq_real,cdf_expMeasure_eq hc,ite_eq_left ha.le]
    exact sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos hc ha)))
  rw [translated,Measure.map_apply (by fun_prop) measurableSet_Iio]
  refine lt_of_lt_of_le (show 0 < expMeasure c (Iic a) from ?_) (measure_mono ?_)
  · exact pos_iff_ne_zero.mpr fun hz ↦ by simp [measureReal_def,hz] at hp
  · intro x hx
    change x ≤ (m - e) / 2 at hx
    change e + x < m
    linarith

theorem above (_hc : 0 < c) : ∀ᵐ x ∂translated e c, e < x := by
  rw [translated, ae_map_iff (by fun_prop) measurableSet_Ioi]
  filter_upwards [TauCeti.Probability.ae_pos_expMeasure c] with x hx
  exact lt_add_of_pos_right e hx

#print axioms truth_law
#print axioms truth_integrable
#print axioms left_pos

end Asymptotics.LeftEMGEdgeTruth
