module

public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Threshold.ParetoPower
import all Asymptotics.Threshold.ParetoPower
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

/-!
# Power laws at unit beta shapes

A normalized gap with law Beta(a,1) is the negative exponential transform
of an exponential variable with rate a. Rescaling the gap gives the power
law used for joint endpoint and shape inference, in either orientation.

## Deviations

These are exact observation-law identities for a unit shape. They impose
no restriction on the positive opposite shape.
-/

public section

open Set MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.NSBetaEdge

private theorem beta_unit_jacobian {a y : ℝ} (ha : 0 < a) (hy : 0 < y) :
    ENNReal.ofReal |-(exp (-y))| * betaPDF a 1 (exp (-y)) = exponentialPDF a y := by
  have hb : beta a 1 = a⁻¹ := by
    unfold beta
    rw [Gamma_one, mul_one, Gamma_add_one ha.ne']
    field_simp [(Gamma_pos_of_pos ha).ne']
  have hx : exp (-y) < 1 := exp_lt_one_iff.mpr (neg_lt_zero.mpr hy)
  rw [betaPDF, betaPDFReal, ite_eq_left ⟨exp_pos _, hx⟩, exponentialPDF_of_nonneg hy.le,
    ← ENNReal.ofReal_mul (abs_nonneg _), abs_neg, abs_of_pos (exp_pos _),
    hb, sub_self, Real.rpow_zero, Real.rpow_def_of_pos (exp_pos _), log_exp]
  congr 1
  rw [show -y * (a - 1) = -(a * y) + y by ring, exp_add, exp_neg y]
  field_simp

/-- Negative log of a Beta(a,1) variable has exponential rate a. -/
theorem beta_unit_law {a : ℝ} (ha : 0 < a) :
    betaMeasure a 1 = (expMeasure a).map (fun y ↦ exp (-y)) := by
  let f (y : ℝ) := exp (-y)
  have hm : Measurable f := by unfold f; fun_prop
  have hi : Function.Injective f := fun _ _ h ↦ neg_injective (exp_injective h)
  have hr : range f = Ioi 0 := by
    ext x
    constructor
    · rintro ⟨y, rfl⟩
      exact exp_pos _
    · intro hx
      exact ⟨-log x, by unfold f; rw [neg_neg, exp_log hx]⟩
  apply Measure.ext
  intro A hA
  let T := f ⁻¹' A
  have hT : MeasurableSet T := hm hA
  have hd (y : ℝ) : HasDerivWithinAt f (-(exp (-y))) T y := by
    simpa [f] using (hasDerivAt_id y).neg.exp.hasDerivWithinAt (s := T)
  have hj := lintegral_image_eq_lintegral_abs_deriv_mul hT
    (fun y _ ↦ hd y) hi.injOn (betaPDF a 1)
  rw [Measure.map_apply hm hA, betaMeasure, withDensity_apply _ hA]
  change _ = (volume.withDensity (exponentialPDF a)) T
  rw [withDensity_apply _ hT]
  refine Eq.trans ?_ (hj.trans ?_)
  · rw [show f '' T = A ∩ range f from image_preimage_eq_inter_range, hr,
      ← lintegral_indicator hA, ← lintegral_indicator (hA.inter measurableSet_Ioi)]
    apply lintegral_congr
    intro x
    by_cases hx : 0 < x
    · by_cases ha : x ∈ A <;> simp [hx, ha]
    · simp [betaPDF, betaPDFReal, hx]
  · apply lintegral_congr_ae
    filter_upwards [ae_restrict_of_ae ((volume : Measure ℝ).ae_ne 0)] with y hy
    rcases lt_or_gt_of_ne hy with hy | hy
    · have hn : ¬ f y < 1 := not_lt.mpr (one_lt_exp_iff.mpr (neg_pos.mpr hy)).le
      simp [betaPDF, betaPDFReal, hn, exponentialPDF_of_neg hy]
    · exact beta_unit_jacobian ha hy

/-- Rescale a normalized beta gap to its physical width. -/
theorem power_law_of_normalized {ν : Measure ℝ} {g : ℝ → ℝ} {w a : ℝ}
    (hg : Measurable g) (hw : 0 < w) (ha : 0 < a)
    (h : ν.map (fun x ↦ g x / w) = betaMeasure a 1) :
    ν.map g = Threshold.powerLaw w a := by
  have hh := congrArg (fun m : Measure ℝ ↦ m.map (fun t ↦ w * t)) h
  rw [beta_unit_law ha, Measure.map_map (by fun_prop) (by fun_prop),
    Measure.map_map (by fun_prop) (by fun_prop)] at hh
  simpa [Function.comp_def, mul_div_cancel₀ _ hw.ne', Threshold.powerLaw] using hh

/-- With unit lower shape the distance from the upper endpoint is power distributed. -/
theorem lower_power_law {z : EuclideanSpace ℝ (Fin 4)}
    (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : z 2 = 1) :
    (NSBetaJoint.physicalLaw z).map (fun x ↦ z 1 - x) =
      Threshold.powerLaw (z 1 - z 0) (z 3) := by
  apply power_law_of_normalized (by fun_prop) (sub_pos.mpr hz.1) hz.2.2
  rw [reflectedLaw hz, ha]

/-- With unit upper shape the distance from the lower endpoint is power distributed. -/
theorem upper_power_law {z : EuclideanSpace ℝ (Fin 4)}
    (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (hb : z 3 = 1) :
    (NSBetaJoint.physicalLaw z).map (fun x ↦ x - z 0) =
      Threshold.powerLaw (z 1 - z 0) (z 2) := by
  apply power_law_of_normalized (by fun_prop) (sub_pos.mpr hz.1) hz.2.1
  rw [normalizedLaw hz, hb]

end Asymptotics.NSBetaEdge

end
