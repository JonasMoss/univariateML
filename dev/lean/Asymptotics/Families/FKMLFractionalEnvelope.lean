module

public import Asymptotics.Families.FKMLFractionalHolder
public import Asymptotics.Families.FKMLFractionalMass
import all Asymptotics.Families.FKMLFractionalMass
import all Asymptotics.Confine.AffinityWindow
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false

/-! # An integrable Hölder envelope for FKML square-root likelihood ratios

At the true parameter the reciprocal density is the quantile Jacobian.
Its two endpoint powers integrate against the uniform probability law.
The square-root ratio estimate therefore requires no sample density floor.

## Deviations

Both shapes are in the open fractional interval. The radius and Hölder
exponent depend on the true parameter.
-/

public section

open Set Real MeasureTheory Asymptotics.AffinityWindow

namespace Asymptotics.FKMLFractional

variable {t r : ℝ}

/-- The inverse true density has finite mean for two positive shapes. -/
theorem inv_truth_integrable (ht : 0 < t) (hr : 0 < r) :
    Integrable (fun p ↦ (densityAt t r p (truth t r))⁻¹) unitLaw := by
  have hi : Integrable (fun p : ℝ ↦ p ^ (t - 1)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by linarith)
  have hj : Integrable (fun p : ℝ ↦ p ^ (r - 1)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr (by linarith)
  refine ((hi.add (reflected_inside_law.integrable_comp hj)).const_mul t).congr ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  have h0 : 0 < 1+t/r := by positivity
  have hh := gap_inside ht hr hp
  have he : gap t r p = (1+t/r)*gap t r p/(1+t/r) := by field_simp
  simp only [densityAt, truth, spanUnits, inside, ite_eq_left hp, add_zero, mul_zero,
    ite_eq_left (And.intro hh.1 hh.2), Pi.add_apply, Function.comp_apply]
  rw [density_formula ht hr h0 hp he, div_self h0.ne', one_div, inv_inv]
  rfl

/-- The root-ratio envelope in the local FKML likelihood chart. -/
theorem ratio_holder (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ R > 0, ∃ γ : ℝ, 0 < γ ∧ ∃ g : ℝ → ℝ, (∀ x, 0 ≤ g x) ∧ Measurable g ∧
      Integrable g unitLaw ∧
      ∀ x, ∀ a ∈ Metric.ball (truth t r) R, ∀ b ∈ Metric.ball (truth t r) R,
        rootRatio (densityAt t r) (truth t r) a x - rootRatio (densityAt t r) (truth t r) b x ≤
          ‖a - b‖ ^ γ * g x := by
  obtain ⟨R,C,γ,hR,hC,hγ,hh⟩ := density_holder ht hr
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  let g := fun x ↦ √(C / densityAt t r x (truth t r))
  have hm : Measurable g :=
    (measurable_const.div (densityAt_measurable t r (truth t r))).sqrt
  refine ⟨R,hR,γ/2,half_pos hγ,g,fun _ ↦ sqrt_nonneg _,hm,?_,?_⟩
  · apply (((inv_truth_integrable ht0 hr0).const_mul C).add
      (integrable_const (1 : ℝ))).mono' hm.aestronglyMeasurable
    filter_upwards with p
    rw [Real.norm_eq_abs, abs_of_nonneg (show 0 ≤ g p from sqrt_nonneg _)]
    have he : (g p)^2 = C * (densityAt t r p (truth t r))⁻¹ := by
      unfold g
      rw [sq_sqrt (div_nonneg hC.le (truth_pos ht0 hr0 p).le), div_eq_mul_inv]
    change g p ≤ C * (densityAt t r p (truth t r))⁻¹ + 1
    nlinarith only [he,sq_nonneg (g p - 1/2)]
  intro x a ha b hb
  apply root_holder (truth_pos ht0 hr0 x) (density_nonneg t r x b) hC.le (norm_nonneg _)
  rw [mul_comm]
  exact (le_abs_self _).trans (hh x a ha b hb)

end Asymptotics.FKMLFractional
