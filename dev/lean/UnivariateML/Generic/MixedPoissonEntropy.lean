module
public import UnivariateML.Generic.MixedPoisson

set_option linter.style.header false

/-! # Finite entropy for a mixed count distribution with finite mean

## Deviations

The bound assumes a positive mixing rate almost surely and a finite
first moment of the count law. It gives no uniform entropy estimate.
-/

public section
open MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace UnivariateML.MixedPoisson

/-- The first moment bounds the entropy by comparison to a geometric mass. -/
theorem integrable_log_of_summable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {r : Ω → ℝ}
    (hr : Measurable r) (hrp : ∀ᵐ z ∂P, 0 < r z)
    (hsum : Summable (fun k : ℕ ↦ (k:ℝ) * mass P r k)) :
    Integrable (fun k ↦ Real.log (mass P r k)) (law P r) := by
  rw [law, integrable_sum_dirac_iff (fun _ ↦ ENNReal.ofReal_ne_top)]
  simp_rw [ENNReal.toReal_ofReal (mass_pos hr hrp _).le]
  have hgeom : Summable (fun k : ℕ ↦ Real.exp (-(k:ℝ))) := by
    simp_rw [show ∀ k : ℕ, -(k:ℝ) = (k:ℝ)*(-1) by intro k; ring, Real.exp_nat_mul]
    exact summable_geometric_of_lt_one (Real.exp_pos _).le (Real.exp_lt_one_iff.mpr (by norm_num))
  refine Summable.of_nonneg_of_le (fun k ↦ mul_nonneg (mass_pos hr hrp k).le (norm_nonneg _))
    (fun k ↦ ?_) (hsum.add hgeom)
  have hq := mass_pos hr hrp k
  have hh := Real.log_le_sub_one_of_pos (div_pos (Real.exp_pos (-(k:ℝ))) hq)
  rw [Real.log_div (Real.exp_pos _).ne' hq.ne', Real.log_exp] at hh
  have hh' := mul_le_mul_of_nonneg_right hh hq.le
  rw [Real.norm_of_nonpos (Real.log_nonpos hq.le (mass_le_one hr hrp k))]
  rw [sub_mul,sub_mul,div_mul_cancel₀ _ hq.ne',one_mul] at hh'
  nlinarith

end UnivariateML.MixedPoisson
end
